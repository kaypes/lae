#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
PREFIX="${LAE_PREFIX:-$HOME/.local}"
BIN_DIR="${LAE_BIN_DIR:-$PREFIX/bin}"
INSTALL_DIR="${LAE_INSTALL_DIR:-$PREFIX/share/lae}"
SKIP_LSP=0
INSTALL_VSCODE=0
INSTALL_GRAM=0

usage() {
    cat <<'EOF'
Uso: ./install.sh [opções]

Instala ou atualiza o interpretador 'lae' e o servidor LSP 'lae-lsp'.

Opções:
  --prefix <dir>   Diretório base de instalação (padrão: ~/.local)
  --bin-dir <dir>  Diretório para os executáveis (padrão: <prefix>/bin)
  --sem-lsp        Instala apenas a CLI 'lae', sem o servidor LSP
  --vscode         Compila e instala a extensão do VS Code / VSCodium
  --gram           Compila e instala a extensão do Gram
  --editores       Compila e instala as extensões do VS Code e do Gram
  -h, --ajuda      Mostra esta ajuda
EOF
}

while [ "$#" -gt 0 ]; do
    case "$1" in
        --prefix)
            PREFIX="$2"
            BIN_DIR="$PREFIX/bin"
            INSTALL_DIR="$PREFIX/share/lae"
            shift 2
            ;;
        --bin-dir)
            BIN_DIR="$2"
            shift 2
            ;;
        --sem-lsp)
            SKIP_LSP=1
            shift
            ;;
        --vscode)
            INSTALL_VSCODE=1
            shift
            ;;
        --gram)
            INSTALL_GRAM=1
            shift
            ;;
        --editores)
            INSTALL_VSCODE=1
            INSTALL_GRAM=1
            shift
            ;;
        -h|--ajuda|--help)
            usage
            exit 0
            ;;
        *)
            echo "Opção desconhecida: $1" >&2
            usage >&2
            exit 2
            ;;
    esac
done

if ! command -v dotnet >/dev/null 2>&1; then
    echo "Erro: 'dotnet' não encontrado no PATH. Instale o SDK .NET 11." >&2
    exit 1
fi

mkdir -p "$BIN_DIR" "$INSTALL_DIR"

echo "==> Compilando e instalando 'lae' em $INSTALL_DIR/cli ..."
TMP_CLI="$(mktemp -d "$INSTALL_DIR/.cli.XXXXXX")"
trap 'rm -rf "$TMP_CLI" "${TMP_LSP:-}" "${TMP_VSCODE:-}" "${TMP_GRAM:-}"' EXIT

dotnet publish "$REPO_DIR/src/Lae.Cli/Lae.Cli.fsproj" \
    -c Release \
    --self-contained false \
    -o "$TMP_CLI" \
    -nologo

rm -rf "$INSTALL_DIR/cli"
mv "$TMP_CLI" "$INSTALL_DIR/cli"
ln -sf "$INSTALL_DIR/cli/Lae.Cli" "$BIN_DIR/lae"
echo "    Instalado: $BIN_DIR/lae"

if [ "$SKIP_LSP" -eq 0 ]; then
    if command -v node >/dev/null 2>&1 && command -v npm >/dev/null 2>&1; then
        echo "==> Compilando e instalando 'lae-lsp' em $INSTALL_DIR/lsp ..."
        TMP_LSP="$(mktemp -d "$INSTALL_DIR/.lsp.XXXXXX")"

        dotnet publish "$REPO_DIR/src/Lae.EditorDiagnostics/Lae.EditorDiagnostics.fsproj" \
            -c Release \
            --self-contained false \
            -p:UseAppHost=false \
            -o "$TMP_LSP/bin" \
            -nologo

        cp "$REPO_DIR/editors/vscode/server.js" \
           "$REPO_DIR/editors/vscode/completion.js" \
           "$REPO_DIR/editors/vscode/package.json" \
           "$REPO_DIR/editors/vscode/package-lock.json" \
           "$TMP_LSP/"

        (cd "$TMP_LSP" && npm ci --omit=dev --silent)

        # Também mantém editors/vscode/bin atualizado para desenvolvimento local
        mkdir -p "$REPO_DIR/editors/vscode/bin"
        cp -R "$TMP_LSP/bin/." "$REPO_DIR/editors/vscode/bin/"

        rm -rf "$INSTALL_DIR/lsp"
        mv "$TMP_LSP" "$INSTALL_DIR/lsp"

        rm -f "$BIN_DIR/lae-lsp"
        cat > "$BIN_DIR/lae-lsp" <<EOF
#!/usr/bin/env sh
set -eu
if [ "\$#" -eq 0 ]; then
    exec node "$INSTALL_DIR/lsp/server.js" --stdio
fi
exec node "$INSTALL_DIR/lsp/server.js" "\$@"
EOF
        chmod +x "$BIN_DIR/lae-lsp"
        echo "    Instalado: $BIN_DIR/lae-lsp"
    else
        echo "==> Aviso: 'node'/'npm' não encontrados; pulando instalação do 'lae-lsp'."
    fi
fi

if [ "$INSTALL_VSCODE" -eq 1 ]; then
    if ! command -v node >/dev/null 2>&1 || ! command -v npm >/dev/null 2>&1; then
        echo "Erro: 'node' e 'npm' são necessários para --vscode." >&2
        exit 1
    fi

    VSCODE_CLIS=()
    for cli in code codium code-insiders; do
        if command -v "$cli" >/dev/null 2>&1; then
            VSCODE_CLIS+=("$cli")
        fi
    done

    if [ "${#VSCODE_CLIS[@]}" -eq 0 ]; then
        echo "Erro: nenhum executável de VS Code ('code', 'codium', 'code-insiders') encontrado no PATH." >&2
        exit 1
    fi

    echo "==> Compilando e empacotando extensão do VS Code ..."
    TMP_VSCODE="$(mktemp -d "${TMPDIR:-/tmp}/lae-vscode.XXXXXX")"
    (
        cd "$REPO_DIR/editors/vscode"
        npm ci --silent
        npm run build
        npx --yes @vscode/vsce package -o "$TMP_VSCODE/lae.vsix"
    )

    for cli in "${VSCODE_CLIS[@]}"; do
        echo "    Instalando extensão em '$cli' ..."
        "$cli" --install-extension "$TMP_VSCODE/lae.vsix" --force
    done
fi

if [ "$INSTALL_GRAM" -eq 1 ]; then
    if ! command -v cargo >/dev/null 2>&1; then
        echo "Erro: 'cargo' (Rust) é necessário para --gram." >&2
        exit 1
    fi
    if ! command -v npx >/dev/null 2>&1 || ! command -v node >/dev/null 2>&1; then
        echo "Erro: 'node' e 'npx' são necessários para --gram." >&2
        exit 1
    fi

    if command -v rustup >/dev/null 2>&1; then
        rustup target add wasm32-wasip2 >/dev/null 2>&1 || true
    fi

    echo "==> Compilando extensão do Gram (WASM + gramática Tree-sitter) ..."
    (
        cd "$REPO_DIR/editors/gram"
        cargo build --release --target wasm32-wasip2
    )

    GRAM_EXT_ROOT="${XDG_DATA_HOME:-$HOME/.local/share}/gram/extensions"
    GRAM_INSTALLED="$GRAM_EXT_ROOT/installed"
    mkdir -p "$GRAM_INSTALLED"
    TMP_GRAM="$(mktemp -d "$GRAM_INSTALLED/.lae.XXXXXX")"
    mkdir -p "$TMP_GRAM/grammars"

    cp "$REPO_DIR/editors/gram/extension.toml" "$TMP_GRAM/"
    cp "$REPO_DIR/editors/gram/target/wasm32-wasip2/release/lae_gram.wasm" "$TMP_GRAM/extension.wasm"
    cp -R "$REPO_DIR/editors/gram/languages" "$TMP_GRAM/languages"

    (
        cd "$REPO_DIR/editors/gram/tree-sitter-lae"
        npx --yes tree-sitter-cli build --wasm -o "$TMP_GRAM/grammars/lae.wasm"
    )

    rm -rf "$GRAM_INSTALLED/lae"
    mv "$TMP_GRAM" "$GRAM_INSTALLED/lae"

    node - "$GRAM_EXT_ROOT/index.json" "$GRAM_INSTALLED/lae" <<'EOF'
const fs = require("node:fs");
const [indexPath, extPath] = process.argv.slice(2);
let index = { extensions: {}, themes: {}, icon_themes: {}, languages: {} };
if (fs.existsSync(indexPath)) {
    index = JSON.parse(fs.readFileSync(indexPath, "utf8"));
}
index.extensions ??= {};
index.themes ??= {};
index.icon_themes ??= {};
index.languages ??= {};
index.extensions.lae = {
    path: extPath,
    manifest: {
        id: "lae",
        name: "lae",
        version: "0.0.1",
        schema_version: 1,
        description: "Autocomplete, realce de sintaxe e diagnósticos em português para a linguagem lae",
        repository: "https://github.com/kaypes/lae",
        authors: ["kaypes"],
        lib: { kind: "Rust", version: null },
        themes: [],
        icon_themes: [],
        languages: ["languages/lae"],
        grammars: {
            lae: {
                repository: "https://github.com/kaypes/lae",
                rev: "main",
                path: "editors/gram/tree-sitter-lae",
            },
        },
        language_servers: {
            lae: {
                language: null,
                languages: ["lae"],
                language_ids: {},
                code_action_kinds: null,
            },
        },
        snippets: null,
        capabilities: [],
    },
    dev: false,
};
index.languages.lae = {
    extension: "lae",
    path: "languages/lae",
    matcher: { path_suffixes: ["lae"], first_line_pattern: null },
    hidden: false,
    grammar: "lae",
};
fs.writeFileSync(indexPath, JSON.stringify(index, null, 2));
EOF

    echo "    Instalado: $GRAM_INSTALLED/lae (reinicie o Gram para recarregar)"
fi

echo ""
echo "Instalação concluída!"
case ":$PATH:" in
    *":$BIN_DIR:"*) ;;
    *)
        echo "Aviso: '$BIN_DIR' não está no seu PATH."
        echo "Adicione ao seu shell (~/.bashrc ou ~/.zshrc):"
        echo "  export PATH=\"$BIN_DIR:\$PATH\""
        ;;
esac
