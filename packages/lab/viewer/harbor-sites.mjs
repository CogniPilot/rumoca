import {cameraShoreMount,harborWreckApproach,harborSailingStart,surveyCell,surveyFacet} from './generated/scene-projections.mjs';
import fleet from './generated/fleet.json' with {type:'json'};
import stations from './generated/stations.json' with {type:'json'};
import survey from './generated/island.json' with {type:'json'};

// Local ENU metres. BedGrid surveys north first at each east coordinate.
const {bed,boulders,starts,...shelf}=survey;
export {starts};
export const {windBearing,windSpeed}=starts.wind;
export const startGate=starts.gate;

export function sailingStart(catamaran, courseBearing = windBearing, weatherBearing = courseBearing) {
  const {gateEast,gateNorth,lineLength}=startGate;
  return harborSailingStart(Number(catamaran),courseBearing,weatherBearing,gateEast,gateNorth,lineLength);
}

function facet(samples,cell,rising) {
  const {sw,se,nw,ne,u,v,dx,dy}=cell;
  return surveyFacet(samples[sw],samples[se],samples[nw],samples[ne],u,v,dx,dy,rising);
}
const bedCenter=(bed.min+bed.max)/2,bedSpan=bed.max-bed.min;
export const harborBed = {
  ...bed, boulders,
  plane(east,north) {
    const cell=surveyCell(east,north,bedCenter,bedCenter,bedSpan,bedSpan,this.cells,this.cells,1);
    return cell.inside ? facet(this.samples,cell,1) : {height:this.datum,eastSlope:0,northSlope:0};
  },
  height(east,north) {
    return this.plane(east,north).height;
  }
};

harborBed.shelf={
  ...shelf,
  samples: Float32Array.from(shelf.samples),
  vertex(x,y){
    return this.plane(this.center[0]+x,this.center[1]+y)?.height ?? harborBed.datum;
  },
  plane(east,north){
    const {columns,rows,width,height,center}=this;
    const cell=surveyCell(east,north,center[0],center[1],width,height,columns,rows,0);
    if(!cell.inside)return null;
    const face=facet(this.samples,cell,0);
    return {...face,normal:[face.nx,face.ny,face.nz]};
  }
};
harborBed.surfaceHeight=function(east,north,slope){
  const bottom=this.plane(east,north),shelf=this.shelf.plane(east,north);
  const face=shelf && shelf.height>=bottom.height ? shelf : bottom;
  if(slope){
    slope[0]=face.eastSlope;
    slope[1]=face.northSlope;
  }
  return face.height;
};

// The classic Ocean scene scripts also use the same surface.
globalThis.harborBed=harborBed;

export const abyssSite=Object.freeze(bed.abyss);

// Swim east along the south side of Yatush with the hull ahead on the left.
export const diverWreckStart=Object.freeze(starts.diverStart);

// Local harbor coordinates in metres. Both sites sit on the level outer seabed.
export const wreckSites = [
  {id:'yatush', name:'Yatush', ...starts.yatush},
  {id:'satil', name:'Satil', ...starts.satil},
];

export function wreckSpawnPoint(site,diver){
  const east=site.approachEast??site.east;
  const {heading,x,y,yaw}=harborWreckApproach(site.east,site.north,site.halfLength,site.halfBeam,
    east,site.approachNorth,site.approachTargetEast??site.east);
  if(diver)return {x,y,z:site.approachUp,yaw};
  return {x:east,y:site.approachNorth,z:site.approachUp,yaw:heading};
}

export function wreckApproach(site=wreckSites[0]){
  const {x,y,z,yaw}=wreckSpawnPoint(site,false);
  return {position:[x,y,z],velocity:[0,0,0],heading:yaw};
}

export const islandViews=stations.views;
export function islandMount({mount,tidal,floating},tide=0,sampleSurface){
  const center=shelf.center;
  const frame=cameraShoreMount(...center,...mount,tide,tide,Number(tidal),Number(floating));
  if(!floating||!sampleSurface)return frame;
  const wave=sampleSurface(frame.eyeE,frame.eyeN);
  return cameraShoreMount(...center,...mount,tide,wave,Number(tidal),Number(floating));
}

export const committeePad={...starts.launchPad,...starts.pad};
export const islandPad={...starts.island,...starts.pad,roof:starts.roof};

function berthPosition({site,wreck},member){
  if(!site)return {};
  if(wreck)return wreckSpawnPoint(starts[site],member.poseInput==='diver');
  if(site==='launch'&&member.starts==='sailing'){
    const sail=sailingStart(member.catamaran);
    return {x:sail.launchEast,y:sail.launchNorth};
  }
  return starts[site];
}

export function fixedSpawnPoints(vehicle){
  const member=fleet.find(v=>v.id===vehicle);
  return stations.berths.filter(b=>b.groups.includes(member?.starts??'default')).map(berth=>{
    const {id,label,site}=berth;
    const point={id,label,...berthPosition(berth,member)};
    if(site&&member.poseInput)point[member.poseInput]=true;
    return point;
  });
}

export const islandWalk=fixedSpawnPoints('microduck')[0];

export function entryPose(point){
  if(point?.drone)return {droneStart:point.id};
  if(point?.diver)return {diverSpawn:Number.isFinite(point.z)?[point.x,point.y,point.z,point.yaw??0]:[point.x,point.y]};
  if(point?.sub)return {subStart:{position:[point.x,point.y,point.z],velocity:[point.ve??0,point.vn??0,point.vu??0],heading:point.yaw??0}};
  if(point?.surface)return {spawn:{launchEast:point.x,launchNorth:point.y,...(point.yaw===undefined?{}:{launchHeading:point.yaw})}};
  return {};
}
