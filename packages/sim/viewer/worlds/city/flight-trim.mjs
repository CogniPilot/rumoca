const axes = [
  ['Pitch','elevatorTrim','ArrowDown','ArrowUp','Up','Down'],
  ['Roll','aileronTrim','ArrowRight','ArrowLeft','Right','Left'],
  ['Yaw','rudderTrim','KeyD','KeyA','Right','Left'],
];
export const trimInputs = axes.map(axis => axis[1]);

export function flightTrim(names, commands) {
  const slots = trimInputs.map(name => names.indexOf(name));
  if (slots.includes(-1)) return;
  const increment = Math.PI/1800;
  const count = i => Math.round(commands[slots[i]] / increment);
  function clear() { for (const offset of slots) commands[offset] = 0; }
  function adjust(code) {
    if (code === 'Home') { clear(); return true; }
    const i = axes.findIndex(axis => axis[2] === code || axis[3] === code);
    if (i === -1) return false;
    const next = count(i) + (axes[i][2] === code ? -1 : 1);
    commands[slots[i]] = Math.max(-50,Math.min(50,next))*increment;
    return true;
  }
  function value(i) {
    const n = count(i);
    return n ? axes[i][n < 0 ? 4 : 5] + ' ' + (Math.abs(n)/10).toFixed(1) + '°' : '0°';
  }
  function status() {
    const labels = axes.map(([label],i) => count(i) ? label + ' ' + value(i) : '').filter(Boolean);
    return labels.length ? ' · Trim ' + labels.join(' · ') : '';
  }
  function mount(parent) {
    const panel = document.createElement('fieldset');
    panel.className = 'flight-trim';
    panel.append(Object.assign(document.createElement('legend'), {textContent:'Surface trim'}));
    function button(text,code) {
      const key = Object.assign(document.createElement('button'),{type:'button',textContent:text});
      key.addEventListener('click',()=>{adjust(code); update();});
      return key;
    }
    const labels = axes.map(([name,,negative,positive,low,high])=>{
      const label = document.createElement('output');
      panel.append(name,button(low,negative),label,button(high,positive));
      return label;
    });
    panel.append(button('Reset trim','Home'));
    parent.insertBefore(panel,parent.querySelector('#cityKeys'));
    function update() {
      labels.forEach((label,i)=>{ if (label.textContent !== value(i)) label.textContent = value(i); });
    }
    update();
    return update;
  }
  return {adjust,status,mount};
}
