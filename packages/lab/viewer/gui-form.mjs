import {FormValue, LoadProgress} from './gui-actions.mjs';
import {readyStep, startup} from './gui-launcher.mjs';

// The host supplies native editing, file access and events. The shared GUI
// description supplies field types, order, labels, choices and unit conversion.
function node(tag, label) {
  const element=document.createElement(tag);
  if(label!==undefined)element.textContent=label;
  return element;
}

function input(field) {
  const {kind,initialValue,hint,minimum,maximum,stepSize}=field;
  const box=node(kind==='select' ? 'select' : 'input');
  if(kind==='select') {
    for(const option of field.choices) box.add(new Option(option.label,option.value));
  } else if(kind==='file') {
    box.type=kind;
    box.accept=hint;
  } else {
    box.type=kind;
    if(kind==='number') {
      box.min=minimum;
      if(maximum>0)box.max=maximum;
      box.step=stepSize;
      if(hint)box.placeholder=hint;
    }
  }
  if(initialValue!==undefined)box.value=initialValue;
  return box;
}

export function mountFields(root, fields) {
  const controls=new Map();
  function render(group,parent) {
    const rows=new Map();
    for (const field of fields.filter(f=>f.parent===parent).sort((a,b)=>a.row-b.row)) {
      const {row,control,kind,label,unitLabel}=field;
      let element;
      if(kind==='group') {
        element=node('details');
        element.append(node('summary',label));
        render(element,control);
        group.append(element);
      } else if(kind==='status') {
        element=node('output');
        element.setAttribute('aria-label',label);
        element.setAttribute('aria-live','polite');
        group.append(element);
      } else if(kind==='button') {
        element=node('button',label);
        element.type='button';
        let line=rows.get(row);
        if(!line) {
          line=node('div');
          line.className='control-row';
          rows.set(row,line);
          group.append(line);
        }
        line.append(element);
      } else {
        const wrapper=node('label');
        wrapper.className='control-select';
        element=input(field);
        wrapper.append(node('span',unitLabel ? label+' ('+unitLabel+')' : label),element);
        group.append(wrapper);
      }
      if(controls.has(control))throw Error('Duplicate form control '+control);
      controls.set(control,element);
      element.dataset[control]=control;
    }
  }
  root.replaceChildren();
  render(root,undefined);
  if(controls.size!==fields.length)throw Error('Unreachable fields in GUI form');
  return key=>controls.get(key);
}

export function numericFields(fields, read) {
  const values={};
  for(const {kind,control,binding,scale,offset,minimum,maximum} of fields) {
    if(kind!=='number'||!binding)continue;
    const value=read(control);
    if(!Number.isFinite(value))continue;
    values[binding]=FormValue({raw:value,minimum,maximum,scale,offset}).value;
  }
  return values;
}

export function sessionLoading(canvas, signal, name, total=1) {
  const start=performance.now();
  const card=node('div'), status=node('div'), phase=node('strong'), detail=node('span');
  const timer=node('time'), bar=node('progress');
  card.className='session-loading';
  status.setAttribute('role','status');
  timer.setAttribute('aria-hidden','true');
  bar.setAttribute('aria-label',startup.label);
  status.append(phase,detail);
  card.append(status,timer,bar);
  canvas.closest('main').append(card);
  let completed=0;
  function tick() {
    const {seconds,limit,progress}=LoadProgress({elapsed:performance.now()-start,
      sessions:total,completed,barriers:readyStep});
    timer.textContent=seconds+' '+startup.seconds;
    bar.max=limit;
    if(progress>0)bar.value=progress;
    else bar.removeAttribute('value');
  }
  function update({phase:text,steps=0,ready=0}) {
    phase.textContent=text;
    detail.textContent=total===1 ? name : name+' · '+
      startup.count.replace('{ready}',ready).replace('{total}',total);
    completed=steps;
    tick();
  }
  const clock=setInterval(tick,1000);
  function close() {
    clearInterval(clock);
    card.remove();
    signal.removeEventListener('abort',close);
  }
  signal.addEventListener('abort',close,{once:true});
  update({phase:startup.phases[0]});
  return {update,close};
}
