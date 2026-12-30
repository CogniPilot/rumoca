import {mapRunways} from './chart-runways.mjs';
import {layers,style,MapGesture,MapLine,MapPinch,MapZoom} from './gui-charts.mjs';
import {worldChart} from './chart-imagery.mjs';
import {mapLayout, moveChart} from './session-controls.mjs';
import widgets, {legend} from './gui-actions.mjs';
import {frameMeter} from './world-hud.mjs';

function output(parent, name, label) {
  const node = document.createElement('output');
  node.setAttribute('aria-label', label);
  node.setAttribute('aria-live','off');
  node.className = 'session-readout session-' + name;
  node.hidden = true;
  parent.append(node);
  return node;
}

export function liveHeading(title, {entity, world, point}, signal) {
  const preview = title.textContent;
  const location = document.createElement('span');
  location.className = 'session-location';
  location.textContent = [world.name, point.label].join(legend.locationSeparator);
  title.replaceChildren(entity.name, location);
  signal.addEventListener('abort', () => { title.textContent = preview; }, {once:true});
}

function chartGestures(grid,signal,tap,move) {
  const pointers = new Map();
  const location = e => {
    const rect = grid.getBoundingClientRect();
    return [e.clientX-rect.left,e.clientY-rect.top];
  };
  let pinch = 0, start;
  const pair = () => {
    const [a,b=a] = pointers.values();
    return MapPinch({ax:a[0],ay:a[1],bx:b[0],by:b[1],reference:pinch});
  };
  const dragged = ([x,y]) => !start || MapGesture({dx:x-start[0],dy:y-start[1],wheel:0}).dragged;
  grid.addEventListener('wheel',e => {
    e.preventDefault();
    e.stopPropagation();
    const at = location(e);
    move(at,at,MapGesture({dx:0,dy:0,wheel:-e.deltaY}).step);
  },{signal,passive:false});
  grid.addEventListener('pointerdown',e => {
    if (e.button || pointers.size>=2) return;
    grid.setPointerCapture(e.pointerId);
    const at = location(e);
    pointers.set(e.pointerId,at);
    start = pointers.size === 1 ? at : null;
    pinch = pair().baseline;
  },{signal});
  grid.addEventListener('pointermove',e => {
    if (!pointers.has(e.pointerId)) return;
    const at = location(e);
    if (!dragged(at)) return;
    start = null;
    const from = pair();
    pointers.set(e.pointerId,at);
    const {x,y,step,baseline} = pair();
    pinch = baseline;
    move([from.x,from.y],[x,y],step);
  },{signal});
  grid.addEventListener('pointerup',e => {
    if (pointers.has(e.pointerId) && !dragged(location(e))) tap(location(e));
    start = null;
  },{signal});
  grid.addEventListener('lostpointercapture',e => {
    pointers.delete(e.pointerId);
    start = null;
    pinch = 0;
  },{signal});
}

function chartTools(grid,signal,view,placement) {
  const row = document.createElement('div');
  row.className = 'session-zoom session-tools';
  const feedback = document.createElement('span');
  feedback.className = 'chart-feedback';
  feedback.setAttribute('role','status');
  const tools = [];
  let armed;
  function select(tool) {
    armed = tool === armed ? null : tool;
    grid.classList.toggle('plotting',!!armed);
    update();
    for (const [button,id] of tools) button.setAttribute('aria-pressed',String(id === armed));
  }
  function connect() {
    if (!placement.chart || tools.length) return;
    for (const {tool,tool_label} of placement.chart.symbols) {
      if (!tool) continue;
      const button = document.createElement('button');
      button.textContent = tool_label;
      button.setAttribute('aria-pressed','false');
      button.addEventListener('click',() => select(tool),{signal});
      row.append(button);
      tools.push([button,tool]);
    }
  }
  function update() {
    const next = (armed ? placement.chart?.hint : placement.chart?.message) ?? '';
    if (feedback.textContent !== next) feedback.textContent = next;
  }
  function tap(pos) {
    if (!view.layout || !armed) return;
    placement.chart.place(armed,...view.layout.unproject(pos));
    select();
  }
  return {row,connect,tap,feedback,update,cancel:() => select()};
}

function mapControls(grid,view,signal,redraw,tap) {
  const controls = document.createElement('div');
  controls.className = 'session-zoom';
  function add(label,activate,caption=label) {
    const button = document.createElement('button');
    button.setAttribute('aria-label',label);
    button.textContent = caption;
    button.addEventListener('click',() => {activate(); sync(); redraw();},{signal});
    controls.append(button);
    return button;
  }
  function zoom(delta) {
    view.steps = MapZoom({prior:view.steps,delta,limit:style.zoomSteps}).steps;
  }
  const out = add(style.zoomOut,() => zoom(-1),'−');
  const fit = add(style.fit,() => {view.anchor=null;view.steps=0;view.follow=false;});
  const follow = add(style.follow,() => {view.anchor=null;view.steps=0;view.follow=true;});
  const more = add(style.zoomIn,() => zoom(1),'+');
  function sync() {
    out.disabled = view.steps <= -style.zoomSteps;
    more.disabled = view.steps >= style.zoomSteps;
    fit.setAttribute('aria-pressed',String(!view.follow && !view.anchor && view.steps===0));
    follow.setAttribute('aria-pressed',String(view.follow));
  }
  chartGestures(grid,signal,tap,(from,to,step) => {
    if (!view.layout) return;
    moveChart(view,view.layout,from,to,step);
    sync(); redraw();
  });
  sync();
  return controls;
}

function mapImage(grid,world,signal) {
  const chart=worldChart(world,signal,null,grid);
  return ({project,center,halfWidth,halfHeight})=>chart?.draw(center,halfWidth,halfHeight,0,project,
    (image,[x,y,w,h])=>{image.style.transform='translate('+x+'px,'+y+'px) scale('+w+','+h+')';});
}

function overlay(grid, symbols) {
  const nodes = symbols.map(symbol => {
    const color = '#' + symbol.color.toString(16).padStart(6,'0');
    const line = document.createElement('div'), marker = document.createElement('div');
    line.className = 'chart-line';
    marker.className = 'chart-point';
    marker.textContent = symbol.label;
    marker.style.backgroundColor = line.style.backgroundColor = color;
    const [dx,dy] = symbol.offset;
    if (dx || dy) {
      marker.classList.add('chart-callout');
      const pin = MapLine({x:dx,y:dy,u:0,v:0});
      marker.style.setProperty('--stem',pin.length+'px');
      marker.style.setProperty('--angle',pin.angle+'rad');
      marker.style.setProperty('--pin-x',pin.dx+'px');
      marker.style.setProperty('--pin-y',pin.dy+'px');
    }
    grid.append(line,marker);
    return {line,marker,symbol};
  });
  return ({project,marks}, values) => {
    const point = i => project([values[i],values[i+1]]);
    for (const {line,marker,symbol} of nodes) {
      marker.hidden = symbol.visible_when != null && !(values[symbol.visible_when] > 0);
      if (marker.hidden) {
        line.hidden = true;
        continue;
      }
      const [x,y] = point(symbol.index);
      marker.style.transform = 'translate('+(x+symbol.offset[0])+'px,'+(y+symbol.offset[1])+'px)';
      const from = symbol.subject ? marks.at(-1) : symbol.from != null && point(symbol.from);
      line.hidden = !from;
      if (!from) continue;
      const leader = MapLine({x,y,u:from[0],v:from[1]});
      line.style.width = leader.length+'px';
      line.style.transform = 'translate('+x+'px,'+y+'px) rotate('+leader.angle+'rad)';
    }
  };
}

function trackOverlay(grid,{style,roster,bodies},runtime) {
  grid.style.setProperty('--symbol-size',style.symbolSize+'px');
  grid.style.setProperty('--symbol-shape','polygon('+style.silhouette+')');
  grid.style.setProperty('--name-width',style.labelWidth+'px');
  grid.style.setProperty('--name-height',style.labelHeight+'px');
  const nodes = roster.map(entry => {
    const group=document.createElement('div'), symbol=document.createElement('div');
    const line=document.createElement('div'), label=document.createElement('div');
    group.className='chart-track';
    group.style.color=style.colors[entry[style.groupSignal]];
    symbol.className='track-symbol';
    line.className='chart-line';
    label.className='track-label';
    label.textContent=entry[style.labelSignal];
    group.append(line,symbol,label);
    grid.append(group);
    return {group,symbol,line,label};
  });
  return ({trackPoints, captions},subject) => {
    nodes.forEach(({group,symbol,line,label},i) => {
      group.hidden = !captions[i];
      if (group.hidden) return;
      const [x,y] = trackPoints[i], [u,v] = captions[i];
      const {dx,dy,length,angle}=MapLine({x,y,u,v});
      group.setAttribute('aria-current',String(bodies[i]===subject));
      group.style.transform='translate('+x+'px,'+y+'px)';
      const q=bodies[i].quaternion;
      const bearing=runtime.bodyBearing(q.x,q.y,q.z,q.w);
      symbol.hidden=bearing==null;
      if (!symbol.hidden) symbol.style.transform='rotate('+bearing+'deg)';
      line.style.width=length+'px';
      line.style.transform='rotate('+angle+'rad)';
      label.style.transform='translate('+dx+'px,'+dy+'px)';
    });
  };
}

function chart(placement, onAction, signal, runtime) {
  const {point, world} = placement;
  const panel = document.createElement('section');
  panel.className = 'session-map';
  panel.hidden = true;
  const points = world.spawnPoints ?? [];
  const fold = document.createElement('button');
  fold.className = 'chart-fold';
  fold.setAttribute('aria-expanded','true');
  fold.textContent = widgets.minimize.label;
  const grid = document.createElement('div');
  grid.className = 'session-chart';
  panel.style.setProperty('--chart-width',style.width+'px');
  panel.style.setProperty('--marker',style.markerSize+'px');
  panel.style.setProperty('--ownship',style.positionSize+'px');
  panel.style.setProperty('--position','#'+style.position);
  grid.style.aspectRatio = style.width+'/'+style.height;
  const view = {steps:0,follow:false,layer:layers[world.environment ?? world.model]};
  const image = mapImage(grid,world,signal);
  const runways = mapRunways(grid,view.layer);
  const close = document.createElement('button');
  close.textContent = widgets.close.label;
  const spawns = document.createElement('button');
  spawns.className = 'chart-spawns';
  spawns.textContent = style.spawns;
  spawns.hidden = true;
  spawns.setAttribute('aria-pressed','false');
  spawns.addEventListener('click', () => {
    spawns.setAttribute('aria-pressed',String(spawns.getAttribute('aria-pressed') !== 'true'));
    refresh();
  },{signal});
  close.addEventListener('click',() => onAction('map'),{signal});
  const names = (view.layer?.landmarks ?? []).map(({label}) => {
    const name = document.createElement('b');
    name.textContent = label;
    grid.append(name);
    return name;
  });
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
  let current = point.positionENU, drawPaths, drawTracks;
  const refresh = () => update(current);
  const tools = chartTools(grid,signal,view,placement);
  fold.addEventListener('click',() => {
    const compact = panel.classList.toggle('map-compact');
    tools.cancel();
    fold.setAttribute('aria-expanded',String(!compact));
    fold.textContent = compact ? widgets.minimize.activeLabel : widgets.minimize.label;
  },{signal});
  const bar = document.createElement('header');
  bar.append(fold,spawns,close);
  panel.append(bar,grid,mapControls(grid,view,signal,refresh,tools.tap),tools.row,tools.feedback,distance,spawn);
  const observer = new ResizeObserver(refresh);
  observer.observe(grid);
  signal.addEventListener('abort', () => observer.disconnect(), {once:true});
  document.querySelector('main').append(panel);
  signal.addEventListener('abort', () => panel.remove(), {once:true});
  return {panel, update, cancel:tools.cancel};
  function update(pos) {
      current = pos;
      if (panel.hidden || !grid.clientWidth) return;
      const tracks = placement.chartTracks;
      const positions = tracks?.bodies.map(body => body.visible && [body.position.x,-body.position.z]) ?? [];
      spawns.hidden = !tracks && !placement.chart?.symbols?.length;
      const visible = spawns.hidden || spawns.getAttribute('aria-pressed') === 'true';
      const layout = mapLayout(runtime,points,pos,grid.clientWidth,grid.clientHeight,{...view,tracks:positions,spawns:visible});
      view.layout = layout;
      const {marks,tags,width,landmarks} = layout;
      image(layout);
      runways?.(layout);
      if (tracks) {
        drawTracks ??= trackOverlay(grid,tracks,runtime);
        drawTracks(layout,placement.body);
      }
      if (placement.chart?.values) {
        if (!drawPaths) {
          tools.connect();
          drawPaths = overlay(grid,placement.chart.symbols);
        }
        tools.update();
        drawPaths(layout,placement.chart.values);
      }
      landmarks.forEach((pos,i) => {
        names[i].hidden = !pos;
        if (pos) names[i].style.transform = 'translate('+pos[0]+'px,'+pos[1]+'px) translate(-50%,-50%)';
      });
      markers.at(-1).hidden = !!tracks;
      marks.forEach(([x,y],i) => {
        if (leaders[i]) {
          markers[i].hidden = leaders[i].hidden = !visible;
          if (!visible) return;
        }
        const [u,v] = tags[i] ?? [x,y];
        markers[i].style.transform = 'translate('+u+'px,'+v+'px)';
        if (!leaders[i]) return;
        const line = leaders[i].style;
        const leader = MapLine({x,y,u,v});
        line.transform = 'translate('+leader.left+'px,'+leader.top+'px)';
        line.width = leader.width+'px';
        line.height = leader.height+'px';
      });
      const [e,n] = point.positionENU;
      const range = MapLine({x:e,y:n,u:pos[0],v:pos[1]});
      distance.textContent = style.north + ' · ' + range.rounded + ' ' + style.distance + ' · ' + width + ' ' + style.extent;
  }
}

export function instruments({header, placement, onAction, signal, runtime}) {
  const map = placement.district?.flightMap?.instrument(onAction) ?? chart(placement,onAction,signal,runtime);
  const rows = {map:map.panel};
  for (const id of ['compass','telemetry','stats','sticks']) rows[id] = output(header,id,widgets[id].label);
  const meter = frameMeter(rows.stats,signal,runtime,{fpsOnly:true});
  const {body} = placement;
  let lastReadout = -Infinity, lastMap = -Infinity;
  let detail = '', motors = '', showPosition = false, showMotors = false;
  return {
    visible(id, on) {
      if (rows[id]) rows[id].hidden = !on;
      if (id === 'telemetryPosition') showPosition = on;
      if (id === 'telemetryMotors') showMotors = on;
      if (id === 'map') {
        if (!on) map.cancel();
        lastMap = -Infinity;
      } else lastReadout = -Infinity;
    },
    detail(text,rpm) {
      detail = text;
      motors = rpm;
      // PlayerSample already schedules this update, including a paused reset.
      lastReadout = -Infinity;
    },
    held(keys) {
      rows.sticks.textContent = keys.length ? keys.map(code => code.replace(/^(Key|Arrow)/,'')).join(' + ') : legend.neutral;
    },
    update(now, time) {
      meter(now, time);
      const drawMap = !rows.map.hidden && now - lastMap >= legend.periodMs;
      const drawReadout = (!rows.telemetry.hidden || !rows.compass.hidden) && now - lastReadout >= legend.periodMs;
      if (!drawMap && !drawReadout) return;
      const {x,y,z} = body.position;
      if (drawMap) {
        lastMap = now;
        map.update([x,-z]);
      }
      if (drawReadout) {
        lastReadout = now;
        const q=body.quaternion;
        const heading=runtime.compassText(q.x,q.y,q.z,q.w);
        if (!rows.compass.hidden) rows.compass.textContent=heading;
        if (!rows.telemetry.hidden) {
          const pose = showPosition ? runtime.positionText(x,-z,y)+'   '+heading : heading;
          rows.telemetry.textContent = [pose,detail,showMotors && motors].filter(Boolean).join('\n');
        }
      }
    }
  };
}
