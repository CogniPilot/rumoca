export const binaryObservationType='application/vnd.ocean.training-f64';

export function observationOffset(headerBytes){
  return Math.ceil((4+headerBytes)/8)*8;
}

const decoder=new TextDecoder('utf-8',{fatal:true});
const littleEndian=new Uint8Array(new Uint16Array([1]).buffer)[0]===1;

export function decodeObservations(buffer,metadata,requested){
  if(buffer.byteLength<4)throw Error('GPU observation header is missing');
  const view=new DataView(buffer),headerBytes=view.getUint32(0,true),offset=observationOffset(headerBytes);
  if(offset>buffer.byteLength)throw Error('Incomplete GPU observation header');
  const info=JSON.parse(decoder.decode(new Uint8Array(buffer,4,headerBytes)));
  if(info.ok!==true||info.token!==metadata.token)throw Error('GPU physics and viewer must use the same FMU version.');
  let width=0;
  const fields=requested.outputs.map(name=>{
    if(!Object.hasOwn(metadata.variables,name))throw Error('Unknown GPU output '+name);
    const [,type,count]=metadata.variables[name];
    if(!['Boolean','Float64'].includes(type)||!Number.isSafeInteger(count)||count<1)throw Error('Invalid GPU output '+name);
    const field={name,logical:type==='Boolean',count,start:width};
    width+=count;
    return field;
  });
  const lanes=requested.lanes.length,valuesCount=width*lanes;
  if(!Number.isSafeInteger(valuesCount)||info.observationBytes!==valuesCount*8||buffer.byteLength-offset!==valuesCount*8){
    throw Error('Incomplete GPU observation buffer');
  }
  const values=littleEndian?new Float64Array(buffer,offset,valuesCount):Float64Array.from(
    {length:valuesCount},(_,i)=>view.getFloat64(offset+i*8,true));
  function booleanValue(value){
    if(value!==0&&value!==1)throw Error('Invalid GPU Boolean observation');
    return value===1;
  }
  info.lanes=new Array(lanes);
  for(let lane=0;lane<lanes;lane++){
    const row={};
    for(const {name,logical,count,start} of fields){
      const index=lane*width+start;
      let result;
      if(count===1)result=logical?booleanValue(values[index]):values[index];
      else{
        result=new Array(count);
        if(logical){for(let i=0;i<count;i++)result[i]=booleanValue(values[index+i]);}
        else{for(let i=0;i<count;i++)result[i]=values[index+i];}
      }
      if(name==='__proto__')Object.defineProperty(row,name,{value:result,enumerable:true,configurable:true,writable:true});
      else row[name]=result;
    }
    info.lanes[lane]=row;
  }
  return info;
}
