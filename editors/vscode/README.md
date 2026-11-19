# lae para VS Code

A extensão abre arquivos `.lae`, realça a sintaxe e configura comentários, delimitadores e indentação de quatro espaços. O servidor de linguagem usa o parser do `Lae.Core` para indicar erros léxicos e sintáticos em português, inclusive em alterações ainda sem salvar.

O autocomplete sugere palavras da linguagem, tipos, funções nativas e nomes visíveis no documento. Depois de `->`, mostra os campos das estruturas. Em chamadas conhecidas, sugere os argumentos nomeados.

## Desenvolvimento

Use o SDK .NET 11, Node.js 22 ou superior e VS Code 1.103 ou superior. Execute estes comandos na pasta da extensão.

```sh
npm ci
npm run build
npm test
```

Abra a pasta no VS Code e pressione F5 para testar em uma janela de desenvolvimento. Para gerar o pacote local, execute `npx @vscode/vsce package` e instale o arquivo `.vsix` pelo menu Extensões.
