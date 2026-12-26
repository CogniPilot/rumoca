// Phase, ENU sun direction, and exposure shared by the Ocean viewports.
export const oceanSkyModes = ['Day', 'Sunset', 'Moonlit', 'Night', 'Cycle', 'Clock'];

export function oceanLighting(sky, time, storm=false, sunFromClock) {
  if (sky === 'Clock' && sunFromClock) {
    const sun = sunFromClock;
    const day = Math.max(0, sun[2]);
    return {sun, altitudeSine: sun[2], moonlight: 0, key: 3.1 * day * (storm ? .45 : 1),
      fill: (.018 + 1.43 * day) * (storm ? .6 : 1), color: day < .18 ? 0xffaf76 : 0xffe6b4};
  }
  const moonlight=Number(sky!=='Night');
  const phase=sky==='Cycle'?time/240:sky==='Sunset'?.055:sky==='Moonlit'||sky==='Night'?-1:.9;
  const z=Math.sin(phase), day=Math.max(0,z), norm=Math.hypot(1,.32);
  return {
    sun:[Math.cos(phase)/norm,.32/norm,z/norm],
    altitudeSine:z,
    moonlight,
    key:(.12*moonlight+3.1*day)*(storm?.45:1),
    fill:(.018+.252*moonlight+1.43*day)*(storm?.6:1),
    color:sky==='Sunset'?0xffaf76:0xffe6b4,
  };
}
