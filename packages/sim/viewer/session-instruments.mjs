import {bearing, mapLayout} from './session-controls.mjs';
import widgets from './gui-actions.mjs';
import {frameMeter} from './world-hud.mjs';

function output(parent, name, label) {
  const node = document.createElement('output');
  node.setAttribute('aria-label', label);
  node.setAttribute('aria-live','off');
  node.className = 'session-stats session-' + name;
  node.hidden = true;
  parent.append(node);
  return node;
}

function chart({point, world}, onAction, signal) {
  const panel = document.createElement('section');
  panel.className = 'session-map';
  panel.hidden = true;
  const points = world.spawnPoints ?? [];
  const name = document.createElement('strong');
  name.textContent = 'North up';
  const grid = document.createElement('div');
  grid.className = 'session-chart';
  const close = document.createElement('button');
  close.textContent = widgets.close.label;
  close.addEventListener('click',() => onAction('map'),{signal});
  const markers = [...points,null].map((p,i) => {
    const mark = document.createElement('span');
    if (p) {
      mark.textContent = i+1;
      mark.title = p.label;
      mark.classList.toggle('current',p === point);
    } else mark.className = 'ownship';
    grid.append(mark);
    return mark;
  });
  const distance = document.createElement('output');
  distance.setAttribute('aria-live','off');
  const spawn = document.createElement('button');
  spawn.textContent = (points.indexOf(point)+1) + '  ' + point.label;
  spawn.setAttribute('aria-label',widgets.spawn.label + ' · ' + point.label);
  spawn.addEventListener('click',() => onAction('spawn'),{signal});
  panel.append(close,name,grid,distance,spawn);
  document.querySelector('main').append(panel);
  signal.addEventListener('abort', () => panel.remove(), {once:true});
  return {
    panel,
    update(pos) {
      const {marks,width} = mapLayout(points,pos,grid.clientWidth,grid.clientHeight);
      marks.forEach(([x,y],i) => { markers[i].style.transform = 'translate('+x+'px,'+y+'px)'; });
      const [e,n] = point.positionENU;
      distance.textContent = Math.round(Math.hypot(pos[0]-e,pos[1]-n)) + ' m from spawn · ' + width + ' m wide';
    }
  };
}

export function instruments({header, canvas, placement, onAction, signal}) {
  const map = chart(placement,onAction,signal);
  const rows = {map:map.panel};
  for (const id of ['compass','telemetry','stats','sticks']) rows[id] = output(header,id,widgets[id].label);
  const meter = frameMeter(rows.stats);
  const {body} = placement;
  let last = -Infinity, detail = '';
  return {
    visible(id, on) {
      if (rows[id]) rows[id].hidden = !on;
      last = -Infinity;
    },
    detail(text) { detail = text ? '\n' + text : ''; },
    held(keys) {
      rows.sticks.textContent = keys.length ? keys.map(code => code.replace(/^(Key|Arrow)/,'')).join(' + ') : 'Inputs neutral';
    },
    update(now, time) {
      meter(now, time);
      if (now - last < 100) return;
      last = now;
      const {x,y,z} = body.position;
      if (!rows.telemetry.hidden) rows.telemetry.textContent =
        'East ' + x.toFixed(1) + ' m   North ' + (-z).toFixed(1) + ' m   Up ' + y.toFixed(1) + ' m' + detail;
      if (!rows.compass.hidden) {
        const hdg = bearing(body.quaternion);
        const name = ['N','NE','E','SE','S','SW','W','NW'][Math.round(hdg/45)%8];
        rows.compass.textContent = 'HDG  ' + String(hdg).padStart(3,'0') + '°  ' + name;
      }
      if (!rows.map.hidden) map.update([x,-z]);
    }
  };
}
