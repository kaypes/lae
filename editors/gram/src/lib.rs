use zed_extension_api::{self as zed, settings::LspSettings, LanguageServerId, Result, Worktree};

struct LaeExtension;

impl zed::Extension for LaeExtension {
    fn new() -> Self {
        Self
    }

    fn language_server_command(
        &mut self,
        language_server_id: &LanguageServerId,
        worktree: &Worktree,
    ) -> Result<zed::Command> {
        let mut env = worktree.shell_env();

        if let Ok(settings) = LspSettings::for_worktree(language_server_id.as_ref(), worktree) {
            if let Some(binary) = settings.binary {
                if let Some(binary_env) = binary.env {
                    env.extend(binary_env);
                }
                if let Some(path) = binary.path {
                    return Ok(zed::Command {
                        command: path,
                        args: binary
                            .arguments
                            .unwrap_or_else(|| vec!["--stdio".to_string()]),
                        env,
                    });
                }
            }
        }

        if let Some(path) = worktree.which("lae-lsp") {
            return Ok(zed::Command {
                command: path,
                args: vec!["--stdio".to_string()],
                env,
            });
        }

        if worktree.read_text_file("editors/vscode/server.js").is_ok() {
            let node = match worktree.which("node") {
                Some(path) => path,
                None => zed::node_binary_path()?,
            };
            let server = format!("{}/editors/vscode/server.js", worktree.root_path());
            return Ok(zed::Command {
                command: node,
                args: vec![server, "--stdio".to_string()],
                env,
            });
        }

        Err(
            "Servidor de linguagem lae não encontrado. Instale o executável 'lae-lsp' no PATH ou configure lsp.lae.binary nas configurações do Gram."
                .to_string(),
        )
    }
}

zed::register_extension!(LaeExtension);
