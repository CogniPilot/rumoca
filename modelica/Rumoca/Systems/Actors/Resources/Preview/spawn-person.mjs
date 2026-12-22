// The selectors are staged from the choices annotations on Actors.Appearance.
export async function spawnEditor(create) {
  const schema = await (await fetch('./actor-choices.json')).json();
  const dialog = document.querySelector('#actor-editor');
  const form = dialog.querySelector('form');
  for (const [field, choices] of Object.entries(schema)) {
    const label = document.createElement('label');
    label.textContent = field[0].toUpperCase()+field.slice(1);
    const select = document.createElement('select');
    select.name = field;
    select.add(new Option('From seed','0'));
    for (const [value, name] of choices) select.add(new Option(name,value));
    label.append(select);
    form.querySelector('fieldset').append(label);
  }
  const configuration = () => Object.fromEntries([...new FormData(form)].map(([k,v]) => [k,Number(v)]));
  function refresh() {
    const entries = Object.entries(configuration()).filter(([k,v]) => k==='seed' || v!==0);
    form.querySelector('output').textContent =
      'Rumoca.Systems.Actors.Walker person(appearance('+entries.map(([k,v])=>k+'='+v).join(', ')+'));';
  }
  form.addEventListener('input', refresh);
  form.querySelector('#vary').onclick = () => {
    form.elements.seed.value = crypto.getRandomValues(new Uint16Array(1))[0];
    refresh();
  };
  document.querySelector('#new-person').onclick = () => { refresh(); dialog.showModal(); };
  form.querySelector('#cancel').onclick = () => dialog.close();
  form.onsubmit = async event => {
    event.preventDefault();
    const button = form.querySelector('[type=submit]');
    button.disabled = true;
    const error = form.querySelector('[role=alert]');
    error.textContent = '';
    try { await create(configuration()); dialog.close(); }
    catch (reason) { error.textContent = reason.message; }
    finally { button.disabled = false; }
  };
}
