#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
PREFIX="${LAE_PREFIX:-$HOME/.local}"
BIN_DIR="${LAE_BIN_DIR:-$PREFIX/bin}"
INSTALL_DIR="${LAE_INSTALL_DIR:-$PREFIX/share/lae}"
SKIP_LSP=0

usage() {
    cat <<'EOF'
Uso: ./install.sh [opções]

Instala ou atualiza o interpretador 'lae' e o servidor LSP 'lae-lsp'.

Opções:
  --prefix <dir>   Diretório base de instalação (padrão: ~/.local)
  --bin-dir <dir>  Diretório para os executáveis (padrão: <prefix>/bin)
  --sem-lsp        Instala apenas a CLI 'lae', sem o servidor LSP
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
trap 'rm -rf "$TMP_CLI" "${TMP_LSP:-}"' EXIT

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
