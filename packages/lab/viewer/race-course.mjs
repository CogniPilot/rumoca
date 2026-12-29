import {RaceGate,RaceLeg,raceCourses as book} from './generated/scene-projections.mjs';

export const courseBuoyCapacity=book.buoyCapacity;
export const courseLegCapacity=book.legCapacity;
const sides=Object.fromEntries(book.rounding);
export const courseExamples=Object.fromEntries(book.examples.map(([key,designation])=>[key,{
  designation,
  coordinates:book[key+'Coordinates'],
  sequence:book[key+'Sequence'].map(([first,second])=>[first,sides[second]??second]),
}]));

function coordinate(value){
  if(!Array.isArray(value)||value.length!==2)return false;
  const [east,north]=value;
  return Number.isFinite(east)&&Number.isFinite(north)&&RaceGate({east,north,otherEast:0,otherNorth:0}).inBounds;
}

export function parseRaceCourse(source){
  const {coordinates,sequence,designation=book.defaultDesignation}=source??{};
  if(!Array.isArray(coordinates)||coordinates.length<2||coordinates.length>courseBuoyCapacity+1||
    !Array.from(coordinates).every(coordinate))
    throw Error(book.coordinateError);
  if(!Array.isArray(sequence)||sequence.length<2||sequence.length>courseLegCapacity+1)
    throw Error(book.routeError);
  if(typeof designation!=='string'||!/^([LMWIOTX])([RGSLW]?)(A?)([1-9])$/.test(designation))
    throw Error(book.nameError);

  function mark(index){
    if(!Number.isInteger(index)||index<0||index>=coordinates.length)
      throw Error('Each coordinate index must be between 0 and '+(coordinates.length-1)+'.');
    return coordinates[index];
  }
  function gate(first,second){
    const [ax,ay]=mark(first),[bx,by]=mark(second);
    if(!RaceGate({east:ax,north:ay,otherEast:bx,otherNorth:by}).separated)throw Error(book.gateError);
    return [first,second];
  }
  gate(0,1);
  const route=Array.from(sequence,(entry,index)=>{
    if(index===sequence.length-1){
      if(!Array.isArray(entry)||entry.length!==2||!Number.isInteger(entry[0])||!Number.isInteger(entry[1]))
        throw Error(book.finishError);
      return gate(...entry);
    }
    if(!Array.isArray(entry)||entry.length!==2)
      throw Error(book.entryError);
    const [first,second]=entry;
    if(typeof second==='number')return gate(first,second);
    mark(first);
    const side=second==='ccw'?'port':second==='cw'?'starboard':second;
    if(side!=='port'&&side!=='starboard')throw Error(book.sideError);
    return [first,side];
  });
  const course={coordinates:coordinates.map(at=>[...at]),sequence:route};
  if(designation!==book.defaultDesignation)course.designation=designation;
  return course;
}

export function formatRaceCourse(course){
  if(!course)return 'null';
  const list=entries=>'[\n'+entries.map(entry=>'    '+JSON.stringify(entry)).join(',\n')+'\n  ]';
  const {coordinates,sequence,designation}=course;
  const label=designation?`,\n  "designation": ${JSON.stringify(designation)}`:'';
  return `{\n  "coordinates": ${list(coordinates)},\n  "sequence": ${list(sequence)}${label}\n}`;
}

export const courseMarkName=index=>index===0?book.pin:index===1?book.committee:book.mark+index;
export const isCourseGate=([,second])=>typeof second==='number';
export function describeRaceCourse(course){
  if(!course)return book.triangle;
  const name=index=>(index<2?'the ':'')+courseMarkName(index);
  const crossing=([first,second])=>"with "+name(first)+book.portLabel+name(second)+book.starboardLabel;
  return [book.triangle[0],
    ...course.sequence.slice(0,-1).map(entry=>{
      const [first,second]=entry;
      return isCourseGate(entry)?book.gateLabel+crossing(entry):
        book.roundLabel+name(first)+book.leaveLabel+second+".";
    }),
    book.finishLabel+crossing(course.sequence.at(-1))];
}

export function courseInputs(course){
  if(!course)return {courseBuoyCount:0,courseLength:0};
  // The FMU stores buoys starting at index 1 and the committee in a fixed last slot.
  const leg=(first,second)=>RaceLeg({first,second:typeof second==='number'?second:0,
    gate:+(typeof second==='number'),port:+(second==='port'),capacity:courseBuoyCapacity});
  const slot=index=>leg(index).firstSlot;
  const positions=new Float64Array(2*(courseBuoyCapacity+1));
  const {coordinates,sequence}=course;
  coordinates.forEach((at,index)=>positions.set(at,(slot(index)-1)*2));
  const legs=sequence.slice(0,-1),route=new Float64Array(3*courseLegCapacity);
  legs.forEach(([first,second],index)=>{
    const {kind,firstSlot,secondSlot}=leg(first,second);
    route.set([kind,firstSlot,secondSlot],index*3);
  });
  return {courseBuoyCount:coordinates.length-1,courseLayout:positions,courseLength:legs.length,
    courseRoute:route,courseFinish:sequence.at(-1).map(slot)};
}
