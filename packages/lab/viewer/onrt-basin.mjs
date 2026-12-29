// The viewer and the headless tow study run these same compiled Modelica models.
import {loadInstance} from './fmi3/instance.mjs';
import {BasinSettings,BowGauge,WaveCut} from './gui-charts.mjs';
import {basinProbe,basinPair} from './generated/scene-projections.mjs';

const {period,wakeStep,vesselStep,substeps,helmDelay,depth,edgeDamping,sections,cutIntervals}=BasinSettings({});
export {period,wakeStep,vesselStep};
export const stateNames = ['east','north','heading','heave','pitch','roll','surge','sway','yawRate',
  'rpm','rudder','propAngle','resistance','thrust','torque','waveOmega','waveNumber','immersedVolume','generatorProfile','plungerTravel','trainDuration','driveDuration'];

export async function loadBasin(inputs={}, read=fetch) {
  const geometry = await read(new URL('./assets/onrt/wake.json', import.meta.url)).then(r=>r.json());
  const vessel=await loadInstance('OnrTumblehome',{...inputs,stations:geometry.stations,
    beamHalf:geometry.beamHalf,bareVolume:geometry.volume.slice(0,sections)},read);
  const unusedHull=new Array(sections).fill(0);
  function wakeInputs(s){
    return {east:s.east,north:s.north,heading:s.heading,pitch:s.pitch,heel:s.roll,
      volume:[...s.immersedVolume,...unusedHull]};
  }
  // The wake FMU samples its displacement history during initialization.
  // Seed it with the vessel's actual release pose and submerged sections.
  const wake=await loadInstance('OnrtWake',{...geometry,period,edgeDamping,
    depth:inputs.depth??depth,separation:0,...wakeInputs(snapshot())},read);
  function snapshot() {
    const values=vessel.getMany(stateNames);
    const s=Object.fromEntries(stateNames.map((name,i)=>[name,values[i]]));
    s.time=vessel.time;
    return s;
  }
  function advance(helmAt) {
    for(let i=0;i<substeps;i++){
      if(helmAt)vessel.set('helm',helmAt(vessel.time+helmDelay));
      vessel.advance(vesselStep);
    }
    const s=snapshot();
    for(const [name,value] of Object.entries(wakeInputs(s)))wake.set(name,value);
    wake.advance(wakeStep);
    return s;
  }
  return {vessel,wake,geometry,advance,snapshot};
}

export function elevation(tile,east,north) {
  const {sw,se,nw,ne,u,v}=basinProbe(tile.length,east,north,period);
  return basinPair(tile[sw],tile[se],tile[nw],tile[ne],u,v).value;
}

export function bowGaugeElevation(s,tile,wave) {
  const {east,north,heading,pitch,roll,waveNumber,waveOmega,time:seconds}=s;
  const {waveDirection,waveAmplitude,initialPhase}=wave;
  const {probeEast,probeNorth,incident}=BowGauge({east,north,heading,pitch,roll,waveNumber,waveOmega,
    seconds,waveDirection,waveAmplitude,initialPhase});
  return elevation(tile,probeEast,probeNorth)+incident;
}

export function waveCutCsv(s,tile) {
  const rows=['time_s,surge_m_s,rpm,x_aft_of_FP_m,offset_to_port_m,wake_elevation_m,inside_undamped_window'];
  for(const strip of [0,1]) {
    for(let station=0;station<=cutIntervals;station++) {
      const {aft,offset,probeEast,probeNorth,inside}=WaveCut({
        east:s.east,north:s.north,heading:s.heading,strip,station
      });
      const level=inside?elevation(tile,probeEast,probeNorth):'';
      rows.push([s.time,s.surge,s.rpm,aft,offset,level,inside].join(','));
    }
  }
  return rows.join('\n')+'\n';
}
