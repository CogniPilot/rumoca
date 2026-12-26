import { lintGutter, linter } from "@codemirror/lint";
import { Compartment } from "@codemirror/state";
import { IEditorTracker } from "@jupyterlab/fileeditor";
import { ILauncher } from "@jupyterlab/launcher";
import { LabIcon } from "@jupyterlab/ui-components";
import { requestLanguageService } from "./editor.mjs";
import modelicaFileSvg from "./modelica-file.svg";
import "./modelica-logo.css";

// Unmodified Modelica Association asset.
// Usage terms: https://github.com/modelica/MA-Logos#ma-logos-usage-terms-and-conditions
const modelicaFileIcon = new LabIcon({ name: "rumoca:modelica-file", svgstr: encodeURIComponent(modelicaFileSvg) });

function positionOffset(doc, { line, character }) {
    const row = doc.line(Math.min(line + 1, doc.lines));
    return row.from + Math.min(character, row.length);
}

const severity = { 1: "error", 2: "warning", 3: "info", 4: "hint" };

async function checkModelica(view) {
    const { doc } = view.state;
    try {
        const diagnostics = await requestLanguageService({
            task: "diagnostics",
            source: doc.toString(),
        });
        return diagnostics.map(({ range, severity: level, message, code }) => {
            const from = positionOffset(doc, range.start);
            const to = positionOffset(doc, range.end);
            return {
                from,
                to: Math.max(to, Math.min(from + 1, doc.length)),
                severity: severity[level] ?? "error",
                message,
                source: code ? `Rumoca ${code}` : "Rumoca",
            };
        });
    } catch (error) {
        console.error("Rumoca Modelica diagnostics", error);
        return [{
            from: 0,
            to: 0,
            severity: "warning",
            message: "Rumoca could not check this file. Edit it to try again.",
        }];
    }
}

const diagnosticsExtension = [linter(checkModelica, { delay: 450 }), lintGutter()];

async function watchFile(widget) {
    const { context } = widget;
    await context.ready;
    if (widget.isDisposed) return;

    const editor = widget.content.editor;
    const diagnostics = new Compartment();
    const extension = () => /\.mo$/i.test(context.path) ? diagnosticsExtension : [];
    const update = () => editor.editor.dispatch({ effects: diagnostics.reconfigure(extension()) });
    editor.injectExtension(diagnostics.of(extension()));
    context.pathChanged.connect(update);
    widget.disposed.connect(() => context.pathChanged.disconnect(update));
}

export default {
    id: "@cognipilot/rumoca-notebook:modelica-diagnostics",
    autoStart: true,
    requires: [IEditorTracker],
    optional: [ILauncher],
    activate(app, files, launcher) {
        app.docRegistry.addFileType({
            name: "modelica",
            displayName: "Modelica",
            extensions: [".mo"],
            mimeTypes: ["text/x-modelica"],
            contentType: "file",
            fileFormat: "text",
            icon: modelicaFileIcon,
        });
        launcher?.add({
            command: "fileeditor:create-new",
            category: "Other",
            rank: 3,
            args: {
                fileExt: ".mo",
                iconName: modelicaFileIcon.name,
                launcherLabel: "Modelica File",
                paletteLabel: "New Modelica File",
                caption: "Create a new Modelica file",
            },
        });
        files.widgetAdded.connect((_tracker, widget) => void watchFile(widget));
        files.forEach((widget) => void watchFile(widget));
    },
};
