const { LanguageClient, TransportKind } = require("vscode-languageclient/node");

let service;

async function activate(context) {
    service = new LanguageClient(
        "lae",
        "lae",
        { module: context.asAbsolutePath("server.js"), transport: TransportKind.ipc },
        { documentSelector: [{ language: "lae" }] },
    );
    await service.start();
}

async function deactivate() {
    await service?.stop();
}

module.exports = { activate, deactivate };
