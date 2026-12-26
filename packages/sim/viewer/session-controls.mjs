import {style} from './gui-charts.mjs';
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

function labelCenters(points,width,height) {
  const placed = [], gap = style.markerSize+2;
  const offsets = [[0,-1],[1,0],[-1,0],[0,1],[1,-1],[-1,-1],[1,1],[-1,1]];
  for (const [x,y] of points) {
    const choices = [gap,2*gap,3*gap].flatMap(r=>offsets.map(([u,v])=>[x+r*u,y+r*v]));
    placed.push(choices.find(([u,v]) =>
      u>=gap/2 && v>=gap/2 && u<=width-gap/2 && v<=height-gap/2 &&
      placed.every(([a,b]) => Math.hypot(u-a,v-b)>=gap-.1) &&
      points.every(([a,b]) => Math.hypot(u-a,v-b)>=gap*.65)
    ) ?? [x,y]);
  }
  return placed;
}

export function mapLayout(points, here, width, height, {layer, steps=0, follow=false} = {}) {
  const positions = [...points.map(p => p.positionENU), here];
  const center = here.slice(0,2);
  let scale = layer ? layer.span/Math.max(1,width) : .1;
  if (!follow) [width,height].forEach((size,i) => {
    const values = positions.map(p => p[i]);
    if (layer) values.push(...(i === 0 ? [layer.west,layer.east] : [layer.south,layer.north]));
    const lo = Math.min(...values), hi = Math.max(...values);
    center[i] = (hi + lo) * .5;
    scale = Math.max(scale,(hi-lo)/Math.max(1,size-2*style.inset));
  });
  scale /= 2 ** steps;
  const project = ([e,n]) => [(e-center[0])/scale+width*.5, (center[1]-n)/scale+height*.5];
  const bounds = layer && [
    ...project([layer.west,layer.north]),
    (layer.east-layer.west)/scale,
    (layer.north-layer.south)/scale
  ];
  const marks = positions.map(project);
  const tags = labelCenters(marks.slice(0,-1),width,height);
  return {width:Math.round(width*scale), marks, tags, bounds};
}
