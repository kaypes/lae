const { CompletionItemKind: Kind } = require("vscode-languageserver/node");

const identifier = "[_\\p{L}\\p{Nl}][_\\p{L}\\p{Nl}\\p{Nd}]*";
const reserved = "func registro se senao enquanto para em passo retorna const pare continue e ou nega".split(" ");
const literals = ["verdadeiro", "falso", "nulo"];
const types = ["Num", "Bool", "String"];
const builtins = ["imprima", "afirme", "tamanho", "adicionar", "inserir", "remover", "aleatorio"];
const beforeCursor = new RegExp(`${identifier}$`, "u");
const declaration = new RegExp(`^( *)(?:(func|registro|const|para) +)?(${identifier})(.*)$`, "u");
const simpleAssignment = new RegExp(`^(?:\\s*:\\s*\\**${identifier})?\\s*=(?!=)`, "u");
const parameter = new RegExp(`^\\s*(${identifier})`, "u");

function editingCode(text, cursor) {
    const chars = text.split("");
    let hidden = false;

    function erase(start, end, unfinished, fill) {
        if (cursor > start && (cursor < end || (unfinished && cursor === end))) hidden = true;
        for (let i = start; i < end; i += 1) {
            if (chars[i] !== "\r" && chars[i] !== "\n") chars[i] = fill;
        }
    }

    for (let i = 0; i < text.length;) {
        const start = i;
        if (text.startsWith("#[[", i)) {
            let depth = 1;
            i += 3;
            while (i < text.length && depth) {
                if (text.startsWith("#[[", i)) { depth += 1; i += 3; }
                else if (text.startsWith("]]", i)) { depth -= 1; i += 2; }
                else i += 1;
            }
            erase(start, i, depth !== 0, " ");
        } else if (text[i] === "#") {
            while (i < text.length && !/[\r\n]/.test(text[i])) i += 1;
            erase(start, i, true, " ");
        } else if (text[i] === '"') {
            i += 1;
            let closed = false;
            while (i < text.length && !/[\r\n]/.test(text[i])) {
                if (text[i] === '"') { closed = true; i += 1; break; }
                if (text[i] === "\\" && i + 1 < text.length && !/[\r\n]/.test(text[i + 1])) i += 1;
                i += 1;
            }
            erase(start, i, !closed, "~");
        } else i += 1;
    }

    return { source: chars.join(""), hidden };
}

function catalog(source, cursor, caretLine) {
    const globals = new Map();
    const fields = new Map();
    const calls = new Map();
    const blocks = [];
    let enclosing;
    let pastHeader = 0;

    // shortcut: reconhece declarações durante edições parciais, use a árvore quando o parser recuperar erros.
    for (const { 0: text, index } of source.matchAll(/[^\r\n]*(?:\r\n|[\r\n]|$)/gu)) {
        if (index < pastHeader || (index !== caretLine && !text.trim())) continue;
        const indent = /^ */.exec(text)[0].length;
        while (blocks.length && blocks.at(-1).indent >= indent) blocks.pop();
        const owner = blocks.at(-1);
        if (index === caretLine && owner?.kind === "func") enclosing = owner;

        const match = declaration.exec(text.trimEnd());
        if (!match) continue;
        const [, , kind, name, rest] = match;
        if (reserved.includes(name) || literals.includes(name)) continue;
        if (kind === "func" || kind === "registro") {
            const parameters = [];
            const locals = new Map();
            globals.set(name, kind === "func" ? Kind.Function : Kind.Struct);
            blocks.push({ indent, kind, name, parameters, locals });
            calls.set(name, parameters);
            const headerStart = index + match[0].length - rest.length;
            const opener = /^\s*\(([^()]*)\)/.exec(source.slice(headerStart));
            if (opener && kind === "func") {
                pastHeader = headerStart + opener[0].length;
                for (const item of opener[1].split(",")) {
                    const declared = parameter.exec(item);
                    if (declared) parameters.push(declared[1]);
                }
            }
        } else if (owner?.kind === "registro") {
            if (!kind && /^\s*(?:[=:]|$)/.test(rest)) {
                owner.parameters.push(name);
                fields.set(name, Kind.Field);
            }
        } else if (index < cursor && (kind === "const" || kind === "para" || simpleAssignment.test(rest))) {
            const symbols = owner?.kind === "func" ? owner.locals : globals;
            symbols.set(name, kind === "const" ? Kind.Constant : Kind.Variable);
        }
    }
    if (enclosing) {
        for (const name of enclosing.parameters) globals.set(name, Kind.Variable);
        for (const [name, category] of enclosing.locals) globals.set(name, category);
    }
    return { globals, fields, calls };
}

function currentArguments(prefix, calls) {
    if (!/[,(]\s*$/.test(prefix)) return [];
    const levels = [];
    const relevant = new RegExp(`${identifier}|[^\\s]`, "gu");
    let previous;
    for (const [token] of prefix.matchAll(relevant)) {
        if (token === "(") levels.push(calls.get(previous));
        else if (token === "[") levels.push(undefined);
        else if (token === ")" || token === "]") levels.pop();
        previous = token;
    }
    return levels.at(-1) ?? [];
}

function complete(document, position, trigger) {
    const cursor = document.offsetAt(position);
    const caretLine = document.offsetAt({ line: position.line, character: 0 });
    const { source, hidden } = editingCode(document.getText(), cursor);
    if (hidden) return [];

    const prefix = beforeCursor.exec(source.slice(caretLine, cursor))?.[0] ?? "";
    const start = cursor - prefix.length;
    const suffix = /^[_\p{L}\p{Nl}\p{Nd}]*/u.exec(source.slice(cursor))[0];
    const end = cursor + suffix.length;
    const previous = source.slice(caretLine, start);
    const arrow = /->\s*$/.test(previous);
    const typeContext = /^ *func\b.*\)\s*->\s*\**\s*$/.test(previous) || /:\s*\*+\s*$/.test(previous);
    if (trigger === ">" && !arrow) return [];
    const { globals, fields, calls } = catalog(source, cursor, caretLine);
    const range = { start: document.positionAt(start), end: document.positionAt(end) };

    const choices = new Map();
    const add = (names, kind) => names.forEach(name => choices.set(name, { kind }));
    if (typeContext) {
        add(types, Kind.TypeParameter);
        for (const [name, kind] of globals) if (kind === Kind.Struct) choices.set(name, { kind });
    } else if (arrow) {
        for (const [name, kind] of fields) choices.set(name, { kind });
    } else {
        add(reserved, Kind.Keyword);
        add(literals, Kind.Constant);
        add(types, Kind.TypeParameter);
        add(builtins, Kind.Function);
        for (const [name, kind] of globals) choices.set(name, { kind });
        const hasColon = /^ *:/.test(source.slice(end));
        for (const name of currentArguments(source.slice(0, start), calls)) {
            choices.set(name, { kind: Kind.Field, newText: hasColon ? name : `${name}: ` });
        }
    }
    return Array.from(choices, ([label, { kind, newText = label }]) =>
        ({ label, kind, textEdit: { range, newText } }));
}

module.exports = { complete };
