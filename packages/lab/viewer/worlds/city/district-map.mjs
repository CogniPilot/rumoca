// Paths and spawn locations use the same surveyed frame as the vehicle.
export function mountDistrictMap(map, spawns) {
  const panel = document.createElement('details');
  panel.className = 'scene-camera';
  const heading = document.createElement('summary');
  heading.textContent = 'Driving map';
  const contents = document.createElement('div');
  contents.className = 'scene-camera-controls';
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = 320;
  canvas.className = 'district-map';
  canvas.setAttribute('aria-label','Roads and current vehicle position');
  const label = document.createElement('label');
  label.textContent = 'Starting point';
  const select = document.createElement('select');
  select.setAttribute('aria-label','Starting point');
  const address = new URL(location.href);
  for (const spawn of spawns) select.add(new Option(spawn.label,spawn.id));
  select.value = spawns.some(row => row.id === address.searchParams.get('spawn')) ? address.searchParams.get('spawn') : spawns[0].id;
  label.append(select);
  const button = document.createElement('button');
  button.type = 'button';
  button.textContent = 'Restart at starting point';
  button.addEventListener('click', () => {
    address.searchParams.set('spawn',select.value);
    location.assign(address);
  });
  const credit = document.createElement('small');
  contents.append(canvas,label,button);
  if (map.attribution) {
    credit.textContent = map.attribution;
    contents.append(credit);
  }
  panel.append(heading,contents);
  const drawing = canvas.getContext('2d');
  const background = document.createElement('canvas');
  background.width = canvas.width;
  background.height = canvas.height;
  const ctx = background.getContext('2d');
  const [west,south,east,north] = map.bounds;
  const scale = (canvas.width-16)/Math.max(east-west,north-south);
  const x = east => 8+(east-west)*scale;
  const y = northing => 8+(north-northing)*scale;
  ctx.fillStyle='#142830';
  ctx.fillRect(0,0,canvas.width,canvas.height);
  ctx.strokeStyle='#87a7a8';
  ctx.lineWidth=1;
  for (const path of map.paths ?? []) {
    ctx.beginPath();
    path.forEach(([east,north],i) => i ? ctx.lineTo(x(east),y(north)) : ctx.moveTo(x(east),y(north)));
    ctx.stroke();
  }
  for (const [i,point] of spawns.entries()) {
    const px=x(point.east), py=y(point.north);
    ctx.fillStyle='#e5d7a4';
    ctx.beginPath();
    ctx.arc(px,py,2.6,0,Math.PI*2);
    ctx.fill();
    ctx.font='11px system-ui';
    ctx.fillStyle='#f1f5ed';
    const width = ctx.measureText(point.label).width;
    ctx.fillText(point.label, Math.min(px+5, canvas.width-width-4), py+14+i*3);
  }
  return {panel,setPose(east,north,yaw) {
    if (!panel.open) return;
    drawing.drawImage(background,0,0);
    drawing.save();
    drawing.translate(x(east),y(north));
    drawing.rotate(-yaw);
    drawing.fillStyle='#f2b65d';
    drawing.strokeStyle='#10242f';
    drawing.beginPath();
    drawing.moveTo(7,0);
    drawing.lineTo(-4,-4);
    drawing.lineTo(-2,0);
    drawing.lineTo(-4,4);
    drawing.closePath();
    drawing.fill();
    drawing.stroke();
    drawing.restore();
  }};
}
