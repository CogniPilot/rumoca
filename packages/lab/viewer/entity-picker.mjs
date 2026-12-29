export function mountEntityPicker(panel, {list, spawn}, inserted) {
  const button = document.createElement('button');
  button.type = 'button';
  button.textContent = '+';
  button.className = 'explorer-add';
  button.setAttribute('aria-label', 'Add model');

  const form = document.createElement('form');
  const label = document.createElement('label');
  const models = document.createElement('select');
  const submit = document.createElement('button');
  const cancel = document.createElement('button');
  const status = document.createElement('output');
  const dialog = document.createElement('dialog');
  dialog.className = 'entity-picker';
  dialog.setAttribute('aria-label', 'Add model');
  form.method = 'dialog';
  label.append('Model', models);
  submit.textContent = 'Add';
  cancel.textContent = 'Cancel';
  cancel.type = 'button';
  cancel.onclick = () => dialog.close();
  status.setAttribute('role', 'status');
  form.append(label, status, submit, cancel);
  dialog.append(form);
  // A modal lives outside the scrollable details panel.
  panel.after(dialog);
  panel.querySelector('summary').after(button);

  let choices = [], revision = 0;
  const selectedChoice = () => choices[Number(models.value)];
  models.onchange = () => { status.textContent = selectedChoice()?.notice ?? ''; };
  button.onclick = async () => {
    const request = ++revision;
    models.replaceChildren();
    submit.disabled = true;
    status.textContent = 'Loading models…';
    dialog.showModal();
    try {
      const available = await list();
      if (request !== revision || !dialog.open) return;
      choices = available;
      models.replaceChildren(...choices.map(({name, pack}, index) => new Option(pack ? name + ' · ' + pack : name, index)));
      submit.disabled = !choices.length;
      status.textContent = choices.length
        ? selectedChoice()?.notice ?? ''
        : 'No compatible models are available in the known packs.';
    } catch (error) {
      if (request === revision && dialog.open) status.textContent = error.message;
    }
  };
  form.onsubmit = async event => {
    event.preventDefault();
    const choice = selectedChoice();
    if (submit.disabled || !choice) return;
    status.textContent = 'Adding ' + choice.name + '…';
    submit.disabled = models.disabled = cancel.disabled = true;
    try {
      const entity = await spawn(choice);
      dialog.close();
      inserted(entity);
    } catch (error) {
      status.textContent = error.message;
    } finally {
      submit.disabled = models.disabled = cancel.disabled = false;
    }
  };
  dialog.oncancel = event => { if (cancel.disabled) event.preventDefault(); };
}
