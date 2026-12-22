import {actorInstance,angleNames} from './actor-instance.mjs';
import {openFmuSession} from './fmu-session.mjs';
import {renderedLayout,entityPose} from './rendered.mjs';
const animationFields=['distance','speed','seated','hike'];

const cells = (name,length) => Array.from({length},(_,i)=>name+'['+(i+1)+']');

export function cityPopulation(index,base,loader,scene,selector) {
  const layout = renderedLayout(index.variables);
  const actors = [];
  let active;
  const outputNames = [...layout.names,...animationFields.map(k=>'animation.'+k),...angleNames,...cells('actorBody',8)];
  function update(actor,dt) {
    const values=actor.sim.read_bound(actor.read);
    actor.visual.update(entityPose(layout,values,0),values.slice(layout.names.length,layout.names.length+4),dt,values.slice(-36,-8));
    actor.body=values.slice(-8);
  }
  function select(i) {
    if (active) active.visual.root.visible=true;
    active=actors[i];
    selector.value=String(i);
  }
  selector.onchange=()=>{select(Number(selector.value));selector.blur();};
  function spawnOffset() {
    // Stay along the near curb, skipping positions already occupied by another walker.
    let offset=0;
    while (actors.some(a=>Math.hypot(a.body[0]-(-4+offset),a.body[1]-7)<.7)) offset+=.9;
    return offset;
  }
  async function spawn(config) {
    const sim=await openFmuSession({index,base,instanceName:'person'+(actors.length+1)});
    try {
      sim.set_inputs(JSON.stringify([...Object.entries(config).map(([k,v])=>['appearance.'+k,v]),
        ['controlledFacing',1],['facing',Math.PI/2],['spawnOffset[1]',spawnOffset()],['spawnOffset[2]',0],['velocityENU[1]',0],['velocityENU[2]',0]]));
      sim.step(.02);
      const visual=await actorInstance(sim,loader);
      const actor={sim,visual,read:sim.bind_outputs(JSON.stringify(outputNames)),held:''};
      update(actor,0);
      actors.push(actor);
      scene.add(visual.root);
      selector.add(new Option('Actor '+actors.length,String(actors.length-1)));
      select(actors.length-1);
    } catch(error) { sim.free(); throw error; }
  }
  function step(velocity) {
    const nearby=actors.filter(a=>a!==active).sort((a,b)=>{
      const range = actor=>Math.hypot(actor.body[0]-active.body[0],actor.body[1]-active.body[1]);
      return range(a)-range(b);
    });
    for (const actor of actors) {
      const [east,north]=actor===active?velocity:[0,0];
      const input=[['velocityENU[1]',east],['velocityENU[2]',north]];
      if (actor===active) input.push(['facing',velocity[2]]);
      if (actor===active && actors.length>1) {
        for (let i=0;i<4;i++) for (let j=0;j<8;j++)
          input.push(['nearby['+(i+1)+','+(j+1)+']',nearby[i]?.body[j]??0]);
      }
      const encoded=JSON.stringify(input);
      if (encoded!==actor.held) { actor.sim.set_inputs(encoded);actor.held=encoded; }
      actor.sim.step(.02);
    }
  }
  return {spawn,step,get root(){return active.visual.root;},
    update:dt=>actors.forEach(a=>update(a,dt)), free:()=>actors.forEach(a=>a.sim.free())};
}
