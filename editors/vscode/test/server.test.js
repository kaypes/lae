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
