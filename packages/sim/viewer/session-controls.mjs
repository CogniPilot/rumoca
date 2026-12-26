import widgets from './gui-actions.mjs';

export const section = name => Object.entries(widgets)
  .filter(([,w]) => w.section === name).sort(([,a],[,b]) => a.row - b.row);

export function preferenceStore(storage, prefix) {
  const cache = new Map();
  const key = id => prefix + '.' + id;
  return {
    get(id) {
      if (!cache.has(id)) {
        try { cache.set(id, storage?.getItem(key(id))); } catch {}
      }
      return cache.get(id);
    },
    flag(id, fallback) {
      const value = this.get(id);
      return value === 'true' || (value !== 'false' && fallback);
    },
    set(id, value) {
      cache.set(id, String(value));
      try { storage?.setItem(key(id), String(value)); } catch {}
    },
    clear(id) {
      cache.set(id, null);
      try { storage?.removeItem(key(id)); } catch {}
    },
  };
}

export function preferences(storage) {
  const saved = preferenceStore(storage, 'rumoca.sim');
  const values = new Map(), pins = new Map();
  for (const [id, w] of Object.entries(widgets)) {
    if (w.choices?.length) {
      const choice = w.choices.find(c => c.value === saved.get('value.'+id));
      values.set(id, choice?.value ?? w.initialValue);
    }
    if (w.shortcut) {
      pins.set(id, saved.flag('pin.'+id, !!w.pinned));
    }
  }
  return {
    value: id => values.get(id),
    pinned: id => pins.get(id),
    select(id, value) {
      if (!widgets[id]?.choices?.some(c => c.value === value)) return;
      values.set(id,value);
      saved.set('value.'+id, value);
    },
    pin(id) {
      if (!pins.has(id)) return;
      pins.set(id,!pins.get(id));
      saved.set('pin.'+id, pins.get(id));
    },
    reset() {
      for (const id of values.keys()) values.set(id,widgets[id].initialValue);
      for (const id of pins.keys()) pins.set(id,!!widgets[id].pinned);
      for (const id of values.keys()) saved.clear('value.'+id);
      for (const id of pins.keys()) saved.clear('pin.'+id);
    },
  };
}

export function bearing({x,y,z,w}) {
  const angle = Math.atan2(1 - 2*(y*y+z*z), 2*(w*y-x*z));
  return Math.round(angle * 180 / Math.PI + 360) % 360;
}

export function mapLayout(points, here, width, height) {
  const positions = [...points.map(p => p.positionENU), here];
  const east = positions.map(p => p[0]), north = positions.map(p => p[1]);
  const left = Math.min(...east), right = Math.max(...east);
  const top = Math.max(...north), bottom = Math.min(...north);
  const scale = Math.max(.1, (right-left)/Math.max(1,width-32), (top-bottom)/Math.max(1,height-32));
  return {
    width:Math.round(width*scale),
    marks:positions.map(([e,n]) => [
      (e - (left+right)*.5)/scale + width*.5,
      ((top+bottom)*.5 - n)/scale + height*.5
    ]),
  };
}
