// Modified by Rumoca to keep the optional courses clear of the island.
// The start pin and committee boat occupy coordinates 0 and 1.
export const courseBuoyCapacity=8;
export const courseLegCapacity=32;
const pin=[22,-6.5],committee=[-42,-6.5],windward=[-10,-206.5];
export const courseExamples={
  windwardLeeward:{
    designation:'L2',
    coordinates:[pin,committee,windward,[-29,53.5],[9,53.5]],
    sequence:[[2,'port'],[3,4],[2,'port'],[1,0]]
  },
  olympic:{
    designation:'X2',
    coordinates:[pin,committee,windward,[163.2,-106.5],[-22,53.5]],
    sequence:[[2,'port'],[3,'port'],[4,'port'],[2,'port'],[1,0]]
  },
  outerTrapezoid:{
    designation:'OR2',
    coordinates:[pin,committee,windward,[123,-165],[105,15],[141,15],[51,-4],[37,-28]],
    sequence:[[2,'port'],[3,'port'],[4,5],[3,'port'],[4,'port'],[7,6]]
  }
};

const validCoordinate=value=>Number.isFinite(value)&&Math.abs(value)<=2000;
const coordinate=value=>Array.isArray(value)&&value.length===2&&
  validCoordinate(value[0])&&validCoordinate(value[1]);

export function parseRaceCourse(source){
  const {coordinates,sequence,designation='X1'}=source??{};
  if(!Array.isArray(coordinates)||coordinates.length<2||coordinates.length>courseBuoyCapacity+1||
    !Array.from(coordinates).every(coordinate))
    throw Error('Enter east/north coordinates for the pin, committee boat and up to seven more buoys.');
  if(!Array.isArray(sequence)||sequence.length<2||sequence.length>courseLegCapacity+1)
    throw Error('Enter 1 to 32 roundings or gates followed by a finish line.');
  if(typeof designation!=='string'||!/^([LMWIOTX])([RGSLW]?)(A?)([1-9])$/.test(designation))
    throw Error('Enter a valid course designation, such as L1 or OR2.');

  function mark(index){
    if(!Number.isInteger(index)||index<0||index>=coordinates.length)
      throw Error('Each coordinate index must be between 0 and '+(coordinates.length-1)+'.');
    return coordinates[index];
  }
  function gate(first,second){
    const [ax,ay]=mark(first),[bx,by]=mark(second);
    if(Math.hypot(ax-bx,ay-by)<2)throw Error('A gate needs two different marks at least 2 m apart.');
    return [first,second];
  }
  gate(0,1);
  const route=Array.from(sequence,(entry,index)=>{
    if(index===sequence.length-1){
      if(!Array.isArray(entry)||entry.length!==2||!Number.isInteger(entry[0])||!Number.isInteger(entry[1]))
        throw Error('The last sequence entry must contain the two finish-line coordinate indices.');
      return gate(...entry);
    }
    if(!Array.isArray(entry)||entry.length!==2)
      throw Error('Use [index, "port"] or [index, "starboard"] for a rounding and two indices for a gate.');
    const [first,second]=entry;
    if(typeof second==='number')return gate(first,second);
    mark(first);
    const side=second==='ccw'?'port':second==='cw'?'starboard':second;
    if(side!=='port'&&side!=='starboard')throw Error('A rounding needs a mark and a side.');
    return [first,side];
  });
  const course={coordinates:coordinates.map(at=>[...at]),sequence:route};
  if(designation!=='X1')course.designation=designation;
  return course;
}

export function formatRaceCourse(course){
  if(!course)return 'null';
  const list=entries=>'[\n'+entries.map(entry=>'    '+JSON.stringify(entry)).join(',\n')+'\n  ]';
  const {coordinates,sequence,designation}=course;
  const label=designation?`,\n  "designation": ${JSON.stringify(designation)}`:'';
  return `{\n  "coordinates": ${list(coordinates)},\n  "sequence": ${list(sequence)}${label}\n}`;
}

export const courseMarkName=index=>index===0?'start pin':index===1?'committee boat':'mark '+index;
export const isCourseGate=([,second])=>typeof second==='number';
export function describeRaceCourse(course){
  const name=index=>(index<2?'the ':'')+courseMarkName(index);
  const crossing=([first,second])=>`with ${name(first)} to port and ${name(second)} to starboard.`;
  return ['Start between the pin and committee boat.',
    ...course.sequence.slice(0,-1).map(entry=>{
      const [first,second]=entry;
      return isCourseGate(entry)?`Pass through the gate ${crossing(entry)}`:
        `Round ${name(first)}, leaving it to ${second}.`;
    }),
    `Cross the finish line ${crossing(course.sequence.at(-1))}`];
}

export function courseInputs(course){
  if(!course)return {courseBuoyCount:0,courseLength:0};
  // The FMU stores buoys starting at index 1 and the committee in a fixed last slot.
  const slot=index=>index===1?courseBuoyCapacity+1:Math.max(1,index);
  const positions=new Float64Array(2*(courseBuoyCapacity+1));
  const {coordinates,sequence}=course;
  coordinates.forEach((at,index)=>positions.set(at,(slot(index)-1)*2));
  const legs=sequence.slice(0,-1),route=new Float64Array(3*courseLegCapacity);
  legs.forEach(([first,second],index)=>{
    const values=typeof second==='number'?[2,slot(first),slot(second)]:[second==='port'?1:-1,slot(first),1];
    route.set(values,index*3);
  });
  return {courseBuoyCount:coordinates.length-1,courseLayout:positions,courseLength:legs.length,
    courseRoute:route,courseFinish:sequence.at(-1).map(slot)};
}
