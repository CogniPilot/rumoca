// Phase, ENU sun direction, and exposure shared by the Ocean viewports.
export function oceanLighting(sky, time, storm=false) {
  const phase=sky==='Cycle'?time/240:sky==='Sunset'?.055:sky==='Moonlit'?-1:.9;
  const z=Math.sin(phase), day=Math.max(0,z), norm=Math.hypot(1,.32);
  return {
    sun:[Math.cos(phase)/norm,.32/norm,z/norm],
    altitudeSine:z,
    key:(.12+3.1*day)*(storm?.45:1),
    fill:(.27+1.43*day)*(storm?.6:1),
    color:sky==='Sunset'?0xffaf76:0xffe6b4,
  };
}
