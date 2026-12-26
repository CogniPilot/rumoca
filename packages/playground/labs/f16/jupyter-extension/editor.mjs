import { autocompletion, snippetCompletion } from "@codemirror/autocomplete";
import { LanguageSupport, StreamLanguage } from "@codemirror/language";
import { modelicaKeywords, modelicaTypes } from "./modelica_language.js";

const mime = "text/x-rumoca-modelica-cell";
const header = /^%%modelica(?:\s|$)/;
const keywords = new Set(modelicaKeywords);
const types = new Set(modelicaTypes);
const pending = new Map();
let worker;
let requestId = 0;

function endComment(stream, state) {
    if (stream.skipTo("*/")) {
        stream.match("*/");
        state.blockComment = false;
    } else {
        stream.skipToEnd();
    }
    return "comment";
}

const language = StreamLanguage.define({
    startState: () => ({ blockComment: false }),
    languageData: { commentTokens: { line: "//", block: { open: "/*", close: "*/" } } },
    token(stream, state) {
        if (state.blockComment) return endComment(stream, state);
        if (stream.eatSpace()) return null;
        if (stream.match("//")) {
            stream.skipToEnd();
            return "comment";
        }
        if (stream.match("/*")) {
            state.blockComment = true;
            return endComment(stream, state);
        }
        if (stream.match(/^%%modelica\b/)) {
            stream.skipToEnd();
            return "meta";
        }
        if (stream.match(/^(?:"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')/)) return "string";
        if (stream.match(/^(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?/i)) return "number";
        const identifier = stream.match(/^[A-Za-z_]\w*/);
        if (identifier) {
            if (keywords.has(identifier[0])) return "keyword";
            if (types.has(identifier[0])) return "typeName";
            return "variableName";
        }
        if (stream.match(/^(?:[+\-*/^:=<>.]+)/)) return "operator";
        stream.next();
        return null;
    },
});

function languageWorker() {
    if (worker) return worker;
    const runtime = new URL("../../public/modelica-completion.mjs", location.href);
    worker = new Worker(runtime, { type: "module" });
    worker.onmessage = ({ data: { id, result, error } }) => {
        const request = pending.get(id);
        if (error) request?.reject(new Error(error));
        else request?.resolve(result);
        pending.delete(id);
    };
    worker.onerror = (event) => {
        pending.forEach(({ reject }) => reject(new Error(event.message || "Language worker stopped")));
        pending.clear();
        worker.terminate();
        worker = undefined;
    };
    return worker;
}

export function requestLanguageService(message, context) {
    const id = ++requestId;
    return new Promise((resolve, reject) => {
        languageWorker().postMessage({ id, ...message });
        pending.set(id, { resolve, reject });
        context?.addEventListener("abort", () => {
            pending.delete(id);
            resolve([]);
        });
    });
}

async function complete(context) {
    const { doc } = context.state;
    const line = doc.lineAt(context.pos);
    if (line.number === 1 || !header.test(doc.line(1).text)) return null;
    const match = context.matchBefore(/[A-Za-z_]\w*$/);
    if (!context.explicit && !match && context.state.sliceDoc(context.pos - 1, context.pos) !== ".") {
        return null;
    }
    const items = await requestLanguageService({
        task: "completion",
        source: doc.sliceString(doc.line(1).to + 1),
        line: line.number - 2,
        column: context.pos - line.from,
    }, context).catch((error) => {
        console.error("Rumoca Modelica completion", error);
        return [];
    });
    if (context.aborted) return null;
    return {
        from: match?.from ?? context.pos,
        options: items.map((item) => {
            const option = { label: item.label, detail: item.detail };
            const text = item.insertText ?? item.label;
            return item.insertTextFormat === 2
                ? snippetCompletion(text, option)
                : { ...option, apply: text };
        }),
    };
}

export function activateModelicaEditor(registry, notebooks) {
    registry.addLanguage({
        name: "Rumoca Modelica cell",
        mime,
        support: new LanguageSupport(language, [
            language.data.of({ autocomplete: complete }),
            autocompletion(),
        ]),
    });
    const observed = new WeakSet();
    const attach = (cell) => {
        if (observed.has(cell) || cell.model.type !== "code") return;
        observed.add(cell);
        const shared = cell.model.sharedModel;
        let originalMime = cell.model.mimeType;
        const update = () => {
            if (header.test(shared.getSource().split("\n", 1)[0])) {
                if (cell.model.mimeType !== mime) {
                    originalMime = cell.model.mimeType;
                    cell.model.mimeType = mime;
                }
            } else if (cell.model.mimeType === mime) {
                cell.model.mimeType = originalMime;
            }
        };
        shared.changed.connect(update);
        cell.disposed.connect(() => shared.changed.disconnect(update));
        update();
    };
    const watch = async (panel) => {
        await panel.context.ready;
        if (panel.isDisposed) return;
        const scan = () => panel.content.widgets.forEach(attach);
        const update = () => queueMicrotask(scan);
        const cells = panel.content.model.cells;
        cells.changed.connect(update);
        panel.disposed.connect(() => cells.changed.disconnect(update));
        scan();
    };
    notebooks.widgetAdded.connect((_tracker, panel) => void watch(panel));
    notebooks.forEach((panel) => void watch(panel));
}
