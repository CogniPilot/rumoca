import {cpuTrainingPhysics} from './training-physics.mjs';
import {requireComponentCoSimulation} from './fmi3/co-simulation.mjs';

// Reuse the same packaged FMI component the harbor uses for this boat.
const base=new URL('./whaler/',import.meta.url);
let prepared;
async function readIndex(file){
  const response=await fetch(new URL(file,base),{cache:'no-cache'});
  if(!response.ok)throw Error('Cannot load Boston Whaler FMI data: '+file);
  return response.json();
}
async function prepare(){
  const [{openFmuSession},{scalarNames},manifest]=await Promise.all([
    import(new URL('fmu-session.js',base)),import(new URL('fmu-page-contract.js',base)),
    readIndex('manifest.json')
  ]);
  const index=await readIndex(manifest.index);
  requireComponentCoSimulation(index);
  if(index.modelName!=='BostonWhaler190')throw Error('The Boston Whaler FMI package contains a different plant');
  const variables=Object.fromEntries(index.variables.map(variable=>[variable.name,variable]));
  return {variables,scalarNames,open:parameters=>openFmuSession({base,index,parameters})};
}
function runtime(){
  return prepared??=prepare().catch(error=>{prepared=null;throw error;});
}

export function createLocalTrainingPlant(){
  const sessions=[];
  function close(){
    for(const session of sessions)session.free();
    sessions.length=0;
  }
  return {label:'FMI 3 component on CPU',maxLanes:256,
    async reset(requests){
      close();
      const {variables,scalarNames,open}=await runtime();
      const models=[];
      try{
        for(const values of requests){
          const parameters={},inputs=new Map(),bindings=new Map();
          for(const [name,value] of Object.entries(values)){
            if(variables[name]?.causality==='parameter')parameters[name]=value;
            else inputs.set(name,value);
          }
          const session=await open(parameters);
          sessions.push(session);
          session.set_inputs(JSON.stringify([...inputs]));
          inputs.clear();
          models.push({
            get time(){return session.time();},
            has:name=>Object.hasOwn(variables,name),
            set(name,value){inputs.set(name,value);},
            getMany(names){
              if(!names.length)return [];
              const key=JSON.stringify(names);
              let plan=bindings.get(key);
              if(!plan){
                let offset=0;
                const scalars=[];
                const fields=names.map(name=>{
                  const shape=variables[name]?.dimensions??[];
                  const elements=scalarNames(name,shape);
                  scalars.push(...elements);
                  const field={offset,count:elements.length,array:shape.length>0};
                  offset+=field.count;
                  return field;
                });
                plan={fields,binding:session.bind_outputs(JSON.stringify(scalars))};
                bindings.set(key,plan);
              }
              const data=session.read_bound(plan.binding);
              return plan.fields.map(({offset,count,array})=>array?data.subarray(offset,offset+count):data[offset]);
            },
            advance(dt){
              if(inputs.size){session.set_inputs(JSON.stringify([...inputs]));inputs.clear();}
              session.step(dt);
            }
          });
        }
        return models;
      }catch(error){close();throw error;}
    },
    advance(models,dt){for(const model of models)model.advance(dt);},
    close
  };
}

export function whalerTrainingPhysics(cpuWorkers){
  return cpuTrainingPhysics(createLocalTrainingPlant(),cpuWorkers,async()=>{
    const {variables}=await runtime();
    return {setup:{module:import.meta.url},variables};
  });
}
