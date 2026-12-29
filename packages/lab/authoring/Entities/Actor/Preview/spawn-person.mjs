// The selectors are staged from the choices annotations on Actors.Appearance.
export async function spawnEditor(create, portrait, {
  dialog = document.querySelector('#actor-editor'),
  button = document.querySelector('#new-person'),
} = {}) {
  const response = await fetch(new URL('./actor-choices.json', import.meta.url));
  if (!response.ok) throw new Error('Character Studio choices are unavailable.');
  const schema = await response.json();
  const form = dialog.querySelector('form');
  for (const [field, choices] of Object.entries(schema)) {
    const label = document.createElement('label');
    label.textContent = (field[0].toUpperCase()+field.slice(1)).replace(/([a-z])([A-Z])/g,(_,a,b)=>a+' '+b.toLowerCase());
    const select = document.createElement('select');
    select.name = field;
    select.add(new Option('From seed','0'));
    for (const [value, name] of choices) select.add(new Option(name,value));
    label.append(select);
    form.querySelector('fieldset').append(label);
  }
  const overrides = new Map();
  for (const [name,title,count] of [['identity','Body shape',45],['expression','Facial expression',72]]) {
    const label=document.createElement('label'), channel=document.createElement('select'), weight=document.createElement('input');
    label.textContent=title;
    channel.setAttribute('aria-label',title+' channel');
    weight.setAttribute('aria-label',title+' coefficient');
    weight.type='number';weight.step='.05';weight.value='0';
    for(let i=1;i<=count;i++)channel.add(new Option('Coefficient '+i,i));
    const key=()=>name+'['+channel.value+']';
    channel.oninput=event=>{event.stopPropagation();weight.value=overrides.get(key())??0;};
    weight.oninput=()=>{
      if(weight.valueAsNumber && Number.isFinite(weight.valueAsNumber))overrides.set(key(),weight.valueAsNumber);
      else overrides.delete(key());
    };
    label.append(channel,weight);form.querySelector('#coefficients').append(label);
  }
  const configuration = () => Object.fromEntries([...Array.from(new FormData(form),([k,v])=>[k,Number(v)]),...overrides]);
  let timer;
  const preview=()=>{clearTimeout(timer);timer=setTimeout(()=>{
    if(dialog.open)portrait.update(configuration()).catch(error=>{form.querySelector('[role=alert]').textContent=error.message;});
  },180);};
  form.querySelector('#pose').oninput=e=>{e.stopPropagation();portrait.setPose(Number(e.target.value));};
  function refresh() {
    const entries = Object.entries(configuration()).filter(([k,v]) => k==='seed' || (k==='ease'?v!==.012:v!==0));
    const modifiers=entries.filter(([k])=>!k.includes('[')).map(([k,v])=>k+'='+v);
    for(const [name,count] of [['identity',45],['expression',72]]) {
      const changed=entries.filter(([k])=>k.startsWith(name+'['));
      if(changed.length){
        const clauses=changed.map(([k,v],i)=>(i?'elseif':'if')+' i == '+k.slice(name.length+1,-1)+' then '+v+' ');
        modifiers.push(name+'={'+clauses.join('')+'else 0 for i in 1:'+count+'}');
      }
    }
    form.querySelector('output').textContent =
      'RumPakStd.Entities.Actor.Walker person(appearance('+modifiers.join(', ')+'));';
  }
  form.addEventListener('input',()=>{refresh();preview();});
  form.querySelector('#vary').onclick = () => {
    form.elements.seed.value = crypto.getRandomValues(new Uint16Array(1))[0];
    refresh();preview();
  };
  const open = () => { refresh(); dialog.showModal(); preview(); };
  if (button) button.onclick = open;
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
  return open;
}
