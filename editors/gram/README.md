# lae para Gram

Extensão da linguagem `lae` para o editor [Gram](https://gram-editor.com) (e compatível com Zed).

Fornece:
- Realce de sintaxe, comentários (`#` e `#[[ ... ]]`), delimitadores, indentação de quatro espaços e outline via gramática Tree-sitter em `tree-sitter-lae/`.
- Autocomplete e diagnósticos em português via o servidor LSP compartilhado em `../vscode/server.js` (usando `Lae.Core`).

## Pré-requisitos

- Rust via `rustup` (o Gram compila extensões locais para WebAssembly).
- SDK .NET 11 e Node.js 22+ para o servidor LSP.

## Instalação local no Gram

1. Compile o servidor de diagnósticos na pasta da extensão do VS Code (uma única vez):

```sh
cd ../vscode
npm ci
npm run build
```

2. (Opcional, para usar o LSP fora do repositório `lae`) Instale o wrapper `lae-lsp` no seu `PATH`:

```sh
ln -sf "$(pwd)/lae-lsp" ~/.local/bin/lae-lsp
```

   Como alternativa, configure `lsp.lae.binary` no `settings.json` do Gram:

```json
{
  "lsp": {
    "lae": {
      "binary": {
        "path": "/caminho/para/lae/editors/gram/lae-lsp"
      }
    }
  }
}
```

3. No Gram, abra **Extensions** e escolha **Install Local** apontando para a pasta `editors/gram`.

> **Nota para desenvolvimento local antes de publicar no GitHub:** se a pasta `editors/gram/tree-sitter-lae` ainda não estiver no branch remoto configurado em `extension.toml`, aponte `[grammars.lae].repository` temporariamente para `file:///caminho/absoluto/para/lae` (mantendo `path = "editors/gram/tree-sitter-lae"`).

## Regenerando a gramática Tree-sitter

Se alterar `tree-sitter-lae/grammar.js`, regenere os arquivos C com:

```sh
cd tree-sitter-lae
npx tree-sitter-cli generate --abi 14
```
