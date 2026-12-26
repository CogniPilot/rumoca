import { Dialog, showDialog } from "@jupyterlab/apputils";

const labNotebook = "F16-flight-control.ipynb";
const action = "rumoca:load-published-notebook";

function downloadBackup(model) {
    const filename = labNotebook.replace(".ipynb", "-backup.ipynb");
    const backup = new Blob([JSON.stringify(model.toJSON(), null, 1)], {
        type: "application/x-ipynb+json",
    });
    const url = URL.createObjectURL(backup);
    const link = document.createElement("a");
    link.download = filename;
    link.href = url;
    link.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
}

async function loadPublished(panel) {
    const response = await fetch(new URL("../files/" + labNotebook, location.href), {
        cache: "reload",
    });
    if (!response.ok) throw new Error("The published notebook is unavailable");
    const published = await response.json();
    const answer = await showDialog({
        title: "Load the published F-16 notebook?",
        body: "This replaces the current cells and outputs. You can download a backup first.",
        buttons: [
            Dialog.cancelButton(),
            Dialog.okButton({ label: "Load published notebook", actions: ["load"] }),
            Dialog.okButton({ label: "Download backup and load", actions: ["backup"] }),
        ],
    });
    if (!answer.button.accept) return;
    const { model } = panel.context;
    if (answer.button.actions.includes("backup")) downloadBackup(model);
    model.fromJSON(published);
    await panel.context.save();
}

export function addPublishedNotebookCommand(app, notebooks, menus) {
    const isLab = () => notebooks.currentWidget?.context.path === labNotebook;
    app.commands.addCommand(action, {
        label: "Load published F-16 notebook",
        isEnabled: isLab,
        execute: () => loadPublished(notebooks.currentWidget),
    });
    menus.fileMenu.addGroup([{ command: action }], 80);
    notebooks.currentChanged.connect(() => app.commands.notifyCommandChanged(action));
}
