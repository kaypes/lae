const assert = require('node:assert/strict');
const { fork } = require('node:child_process');
const { once, EventEmitter } = require('node:events');
const path = require('node:path');
const { test } = require('node:test');
const { createProtocolConnection, IPCMessageReader, IPCMessageWriter } = require('vscode-languageserver/node');

const uri = 'file:///exemplo.lae';

function connect(t) {
    const server = fork(path.join(__dirname, '../server.js'), ['--node-ipc']);
    const client = createProtocolConnection(new IPCMessageReader(server), new IPCMessageWriter(server));
    t.after(() => {
        client.dispose();
        server.kill();
    });
    return { client, server };
}

test('publica diagnósticos do parser e os atualiza após edição e fechamento', { timeout: 10_000 }, async (t) => {
    const { client, server } = connect(t);

    const events = new EventEmitter();
    client.onNotification('textDocument/publishDiagnostics', (params) => events.emit('diagnostics', params));
    client.onNotification('window/logMessage', ({ type, message }) => {
        if (type === 1) {
            events.emit('error', new Error(message));
        }
    });
    client.listen();

    const { capabilities } = await client.sendRequest('initialize', { processId: process.pid, rootUri: null, capabilities: {} });
    assert.equal(capabilities.textDocumentSync, 2);
    await client.sendNotification('initialized', {});

    const initial = once(events, 'diagnostics');
    await client.sendNotification('textDocument/didOpen', {
        textDocument: { uri, languageId: 'lae', version: 1, text: 'x = 1\r\nnome = "😀" + @\r\n' }
    });
    const [opened] = await initial;
    assert.equal(opened.uri, uri);
    assert.equal(opened.version, 1);
    assert.equal(opened.diagnostics.length, 1);
    assert.equal(opened.diagnostics[0].code, 'LAE1006');
    assert.match(opened.diagnostics[0].message, /Caractere inesperado.*\nDica: /);
    const range = { start: { line: 1, character: 14 }, end: { line: 1, character: 15 } };
    assert.deepEqual(opened.diagnostics[0].range, range);

    const corrected = once(events, 'diagnostics');
    await client.sendNotification('textDocument/didChange', {
        textDocument: { uri, version: 2 },
        contentChanges: [{ range, text: '"a"' }]
    });
    assert.deepEqual(await corrected, [{ uri, version: 2, diagnostics: [] }]);

    const invalidSyntax = once(events, 'diagnostics');
    await client.sendNotification('textDocument/didChange', {
        textDocument: { uri, version: 3 },
        contentChanges: [{ text: 'se x == 1\n    y = 2\n' }]
    });
    const [changed] = await invalidSyntax;
    assert.equal(changed.version, 3);
    assert.equal(changed.diagnostics[0].code, 'LAE2002');

    const closed = once(events, 'diagnostics');
    await client.sendNotification('textDocument/didClose', { textDocument: { uri } });
    assert.deepEqual(await closed, [{ uri, diagnostics: [] }]);

    await client.sendRequest('shutdown');
    const exited = once(server, 'exit');
    await client.sendNotification('exit');
    assert.deepEqual(await exited, [0, null]);
});

test('completa linguagem e declarações em documentos ainda incompletos', { timeout: 10_000 }, async (t) => {
    const { client } = connect(t);
    client.listen();
    const { capabilities } = await client.sendRequest('initialize', { processId: process.pid, rootUri: null, capabilities: {} });
    assert.deepEqual(capabilities.completionProvider.triggerCharacters, ['>']);
    await client.sendNotification('initialized', {});

    const text = [
        'registro Nó:',
        '    próximo: Nó',
        'const LIMITE = 10',
        'func soma(',
        '    parcela: Num, outra: Num',
        '):',
        '    contador = 1',
        '    para índice em 0..2:',
        '        se',
        '#[[ #[[ ]]',
        'func oculta():',
        ']]',
        'valor = soma(parcela: 1, outrXXX)',
        'valor = Nó(pró)',
        'valor->',
        'valor = "func inventada()"',
        '# se',
        'func nova() -> Nu',
        'valor = 2 >'
    ].join('\r\n');
    await client.sendNotification('textDocument/didOpen', {
        textDocument: { uri, languageId: 'lae', version: 1, text }
    });
    const complete = async (line, character, triggerCharacter) => {
        const items = await client.sendRequest('textDocument/completion', {
            textDocument: { uri },
            position: { line, character },
            context: triggerCharacter ? { triggerKind: 2, triggerCharacter } : { triggerKind: 1 }
        });
        return new Map(items.map(item => [item.label, item]));
    };

    const general = await complete(8, 10);
    for (const name of [
        'se', 'senao', 'enquanto', 'nulo', 'Bool', 'Num', 'imprima', 'afirme', 'tamanho',
        'adicionar', 'inserir', 'remover', 'aleatorio', 'LIMITE', 'soma', 'Nó', 'parcela', 'contador', 'índice'
    ]) {
        assert.ok(general.has(name), `Sugestão esperada: ${name}`);
    }
    assert.deepEqual(general.get('senao').textEdit, {
        range: { start: { line: 8, character: 8 }, end: { line: 8, character: 10 } },
        newText: 'senao'
    });
    assert.ok(!general.has('oculta'));
    assert.ok(!general.has('inventada'));

    const call = await complete(12, 29);
    assert.deepEqual(call.get('outra').textEdit, {
        range: { start: { line: 12, character: 25 }, end: { line: 12, character: 32 } },
        newText: 'outra: '
    });
    assert.ok(!call.has('contador'));
    assert.equal((await complete(13, 14)).get('próximo').textEdit.newText, 'próximo: ');
    assert.deepEqual([...(await complete(14, 7, '>')).keys()], ['próximo']);
    assert.equal((await complete(15, 14)).size, 0);
    assert.equal((await complete(16, 4)).size, 0);
    assert.deepEqual([...(await complete(17, 17)).keys()], ['Num', 'Bool', 'String', 'Nó']);
    assert.equal((await complete(18, 11, '>')).size, 0);

    await client.sendNotification('textDocument/didChange', {
        textDocument: { uri, version: 2 },
        contentChanges: [{ text: 'nova_variável = 1\nnov' }]
    });
    const edited = await complete(1, 3);
    assert.ok(edited.has('nova_variável'));
    assert.ok(!edited.has('soma'));
});
