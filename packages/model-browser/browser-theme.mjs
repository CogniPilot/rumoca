import {browserWidgets, themes} from './gui-browser.mjs';

export function stored(key, fallback) {
  try { return localStorage.getItem(key) ?? fallback; } catch { return fallback; }
}

export function save(key, value) {
  try { localStorage.setItem(key, value); } catch { /* A private window can still use the picker. */ }
}

const key = 'rumoca.gui.theme';
export function themeControl(widget = browserWidgets.theme) {
  const label = document.createElement('label');
  label.className = 'browser-theme';
  const select = document.createElement('select');
  select.setAttribute('aria-label',widget.label);
  for (const {value,label} of themes) select.add(new Option(label, value));
  function preview(value) {
    const pick = id => themes.find(theme => theme.value === id);
    const {value:id, label, ...colors} = pick(value) ?? pick(widget.initialValue) ?? themes[0];
    const root = document.documentElement;
    root.dataset.theme = select.value = id;
    for (const [name,color] of Object.entries(colors)) root.style.setProperty('--gui-'+name,color);
    select.title = widget.label + ' · ' + label;
  }
  label.append(widget.label, select);
  preview(stored(key,widget.initialValue));
  select.onchange = () => { preview(select.value); save(key,select.value); };
  window.addEventListener('storage', event => { if (event.key === key || event.key === null) preview(event.newValue); });
  return label;
}
