const { execFile } = require("node:child_process");
const { join } = require("node:path");
const { promisify } = require("node:util");
const {
    createConnection, DiagnosticSeverity, TextDocuments, TextDocumentSyncKind,
} = require("vscode-languageserver/node");
const { TextDocument } = require("vscode-languageserver-textdocument");
const { complete } = require("./completion");

const connection = createConnection();
const documents = new TextDocuments(TextDocument);
const analyze = promisify(execFile);
const executable = join(__dirname, "bin", "Lae.EditorDiagnostics.dll");
const jobs = new Map();

function location(document, line, column) {
    return document.positionAt(document.offsetAt({ line, character: column }));
}

function convert(document, { span, code, message, hint }) {
    return {
        range: {
            start: location(document, span.StartLine - 1, span.StartCol - 1),
            end: location(document, span.EndLine - 1, span.EndCol),
        },
        code,
        message: hint ? `${message}\nDica: ${hint}` : message,
        source: "lae",
        severity: DiagnosticSeverity.Error,
    };
}

function cancel(uri) {
    const active = jobs.get(uri);
    if (!active) return;
    jobs.delete(uri);
    clearTimeout(active.timer);
    active.controller.abort();
}

function schedule(document) {
    const { uri, version } = document;
    const text = document.getText();
    cancel(uri);
    const controller = new AbortController();

    const timer = setTimeout(async () => {
        try {
            const task = analyze("dotnet", [executable], { signal: controller.signal, timeout: 10_000 });
            task.child.stdin.on("error", () => {});
            task.child.stdin.end(text, "utf8");
            const { stdout } = await task;
            if (controller.signal.aborted) return;
            const result = JSON.parse(stdout);
            connection.sendDiagnostics({ uri, version, diagnostics: result ? [convert(document, result)] : [] });
        } catch (error) {
            if (!controller.signal.aborted) {
                connection.console.error(`Analisador lae indisponível. Confira o .NET 11.\n${error.message}`);
            }
        } finally {
            if (jobs.get(uri)?.controller === controller) jobs.delete(uri);
        }
    }, 250);
    jobs.set(uri, { timer, controller });
}

connection.onInitialize(() => ({
    capabilities: {
        textDocumentSync: TextDocumentSyncKind.Incremental,
        completionProvider: { triggerCharacters: [">"] },
    },
}));

connection.onCompletion(({ textDocument: { uri }, position, context }) => {
    const document = documents.get(uri);
    return document ? complete(document, position, context?.triggerCharacter) : [];
});

documents.onDidChangeContent(({ document }) => schedule(document));
documents.onDidClose(({ document: { uri } }) => {
    cancel(uri);
    connection.sendDiagnostics({ uri, diagnostics: [] });
});
connection.onShutdown(() => {
    for (const uri of jobs.keys()) cancel(uri);
});
documents.listen(connection);
connection.listen();
