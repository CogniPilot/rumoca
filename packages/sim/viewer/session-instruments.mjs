import {layers, style} from './gui-charts.mjs';
import {modelAssetUrl} from './worlds.mjs';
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

function mapControls(grid,view,signal) {
  const controls = document.createElement('div');
  controls.className = 'session-zoom';
  function add(label,activate,caption=label) {
    const button = document.createElement('button');
    button.setAttribute('aria-label',label);
    button.textContent = caption;
    button.addEventListener('click',() => {activate(); sync();},{signal});
    controls.append(button);
    return button;
  }
  function zoom(delta) {
    view.steps = Math.max(-style.zoomSteps,Math.min(style.zoomSteps,view.steps+delta));
  }
  const out = add(style.zoomOut,() => zoom(-1),'−');
  const fit = add(style.fit,() => {view.steps=0;view.follow=false;});
  const follow = add(style.follow,() => {view.steps=0;view.follow=true;});
  const more = add(style.zoomIn,() => zoom(1),'+');
  function sync() {
    out.disabled = view.steps <= -style.zoomSteps;
    more.disabled = view.steps >= style.zoomSteps;
    fit.setAttribute('aria-pressed',String(!view.follow && view.steps===0));
    follow.setAttribute('aria-pressed',String(view.follow));
  }
  grid.addEventListener('wheel',event => {
    event.preventDefault();
    event.stopPropagation();
    zoom(-Math.sign(event.deltaY));
    sync();
  },{signal,passive:false});
  sync();
  return controls;
}

function mapImage(grid,layer,world,signal) {
  if (!layer) return;
  const image = document.createElement('img');
  image.alt = '';
  image.draggable = false;
  image.decoding = 'async';
  image.addEventListener('error',() => image.remove(),{once:true,signal});
  grid.append(image);
  return ([x,y,w,h]) => {
    if (!image.hasAttribute('src')) image.src = modelAssetUrl(world.id,layer.file);
    image.style.transform = 'translate('+x+'px,'+y+'px) scale('+w+','+h+')';
  };
}

function chart({point, world}, onAction, signal) {
  const panel = document.createElement('section');
  panel.className = 'session-map';
  panel.hidden = true;
  const points = world.spawnPoints ?? [];
  const name = document.createElement('strong');
  name.textContent = style.north;
  const grid = document.createElement('div');
  grid.className = 'session-chart';
  panel.style.setProperty('--chart-width',style.width+'px');
  panel.style.setProperty('--marker',style.markerSize+'px');
  panel.style.setProperty('--ownship',style.positionSize+'px');
  panel.style.setProperty('--position','#'+style.position);
  grid.style.aspectRatio = style.width+'/'+style.height;
  const view = {steps:0,follow:false,layer:layers[world.environment ?? world.model]};
  const image = mapImage(grid,view.layer,world,signal);
  const close = document.createElement('button');
  close.textContent = widgets.close.label;
  close.addEventListener('click',() => onAction('map'),{signal});
  const leaders = points.map(() => {
    const line = document.createElement('i');
    line.setAttribute('aria-hidden','true');
    grid.append(line);
    return line;
  });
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
  panel.append(close,name,grid,mapControls(grid,view,signal),distance,spawn);
  document.querySelector('main').append(panel);
  signal.addEventListener('abort', () => panel.remove(), {once:true});
  return {
    panel,
    update(pos) {
      const {marks,tags,width,bounds} = mapLayout(points,pos,grid.clientWidth,grid.clientHeight,view);
      image?.(bounds);
      marks.forEach(([x,y],i) => {
        const [u,v] = tags[i] ?? [x,y];
        markers[i].style.transform = 'translate('+u+'px,'+v+'px)';
        if (!leaders[i]) return;
        const line = leaders[i].style;
        line.transform = 'translate('+Math.min(x,u)+'px,'+Math.min(y,v)+'px)';
        line.width = Math.max(2,Math.abs(x-u))+'px';
        line.height = Math.max(2,Math.abs(y-v))+'px';
      });
      const [e,n] = point.positionENU;
      distance.textContent = Math.round(Math.hypot(pos[0]-e,pos[1]-n)) + ' ' + style.distance + ' · ' + width + ' ' + style.extent;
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
