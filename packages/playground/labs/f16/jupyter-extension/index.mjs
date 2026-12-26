import { IEditorLanguageRegistry } from "@jupyterlab/codemirror";
import { INotebookTracker } from "@jupyterlab/notebook";
import { IMainMenu } from "@jupyterlab/mainmenu";
import { IRenderMimeRegistry } from "@jupyterlab/rendermime";
import { activateModelicaEditor } from "./editor.mjs";
import modelicaDiagnostics from "./file-diagnostics.js";
import { addFlightSimulatorRenderer } from "./flight-simulator.mjs";
import { addPublishedNotebookCommand } from "./published.mjs";

const notebook = {
    id: "@cognipilot/rumoca-notebook:plugin",
    autoStart: true,
    requires: [IEditorLanguageRegistry, INotebookTracker, IMainMenu, IRenderMimeRegistry],
    activate(app, languages, notebooks, menus, renderers) {
        activateModelicaEditor(languages, notebooks);
        addPublishedNotebookCommand(app, notebooks, menus);
        addFlightSimulatorRenderer(renderers, app.serviceManager.serverSettings.baseUrl);
    },
};

export default [notebook, modelicaDiagnostics];
