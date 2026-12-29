import {mountEntityPicker} from './entity-picker.mjs';

function element(name, text, className) {
  return Object.assign(document.createElement(name), {textContent: text, className});
}

export function mountModelExplorer(parent, entities, {open = false, add, initial = 0, camera, panels = []} = {}) {
  const panel = element('details', '', 'model-explorer');
  panel.open = open && !matchMedia('(max-width: 700px)').matches;
  const summary = element('summary', 'Model Explorer', '');
  const tree = element('nav', '', 'explorer-tree');
  tree.setAttribute('aria-label', 'Scene entities');
  const properties = element('section', '', 'explorer-properties');
  const status = element('output', '', 'explorer-status');
  status.setAttribute('role', 'status');
  panel.append(summary, tree, properties, status);
  if (camera) {
    const container = element('section', '', 'scene-panels');
    container.setAttribute('aria-label', 'Scene tools');
    const entries = [panel, camera.panel, ...panels];
    for (const entry of entries) entry.name = 'scene-tools';
    container.append(...entries);
    parent.append(container);
  } else parent.append(panel);

  function readField(field) {
    try {
      return field.read();
    } catch (error) {
      status.textContent = field.label + ' could not be read. ' + error.message;
      return '';
    }
  }

  function appendRows(container, fields) {
    for (const field of fields) {
      const row = element('label', '', 'explorer-row');
      row.append(element('span', field.label, ''));
      if (field.write) {
        const input = document.createElement('input');
        Object.assign(input, {type: 'number', value: readField(field), ...field.range});
        if (field.unit) input.title = field.unit;
        input.addEventListener('change', () => {
          try {
            if (!input.value || !input.checkValidity()) throw Error('Enter a value in the displayed range.');
            field.write(input.valueAsNumber);
            status.textContent = field.label + ' updated.';
          } catch (error) {
            status.textContent = error.message;
          }
          input.value = readField(field);
        });
        row.append(input);
      } else {
        const value = element('span', readField(field), 'explorer-value');
        value.title = field.unit ?? '';
        row.append(value);
      }
      container.append(row);
    }
  }

  function select(index, focus) {
    const entity = entities[index];
    for (const [position, button] of Array.from(tree.children).entries()) {
      button.setAttribute('aria-current', String(position === index));
    }
    if (focus) entity.focus?.();
    camera?.select(entity.label, entity.camera);
    status.textContent = '';
    properties.replaceChildren(element('h2', entity.label, ''));
    appendRows(properties, entity.properties ?? []);
    if (entity.fixed?.length) {
      const fixed = element('details', '', 'explorer-fixed');
      fixed.append(element('summary', 'Other model parameters', ''));
      fixed.addEventListener('toggle', () => {
        if (fixed.open && fixed.childElementCount === 1) appendRows(fixed, entity.fixed);
      });
      properties.append(fixed);
    }
  }

  function addRow(entity, index) {
    const button = element('button', entity.label, entity.depth ? 'explorer-child' : '');
    button.type = 'button';
    button.addEventListener('click', () => select(index, true));
    tree.append(button);
  }
  entities.forEach(addRow);
  if (entities.length) select(initial, false);
  if (add) mountEntityPicker(panel, add, entity => {
    const index = entities.push(entity) - 1;
    addRow(entity, index);
    select(index, true);
  });
  return {panel,select: index => select(index, true)};
}
