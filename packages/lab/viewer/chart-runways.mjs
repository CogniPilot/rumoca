import {
  style, MapBox, MapClearance, OverlayDensity, MapRunway, MapRunwayName, MapRunwayStrip, MapThreshold,
} from './gui-charts.mjs';

// All chart projections take local metres east and north, with screen Y down.
export function runwayAxes(layer, project, pixelsPerMetre) {
  return (layer?.runways ?? []).map(({pavement,inset,ends})=>{
    const [east,north,angle,length,breadth] = pavement;
    const axis = MapRunway({east,north,angle,length,breadth,nearInset:inset[0],farInset:inset[1],
      extension:style.extension,pixels:pixelsPerMetre});
    return {
      dx:axis.dx,dy:axis.dy,ends,width:axis.width,extension:axis.reach,
      pavement:[project([east,north]),project([axis.endEast,axis.endNorth])],
      threshold:[project([axis.nearEast,axis.nearNorth]),project([axis.farEast,axis.farNorth])],
    };
  });
}

export function clearOfRunways(x,y,axes,radius) {
  return axes.every(({dx,dy,pavement:[[ax,ay],[bx,by]],width}) =>
    MapClearance({x,y,ax,ay,bx,by,dx,dy,width,radius}).clear);
}

function line(paint, a, b, color, width) {
  paint.strokeStyle=color;
  paint.lineWidth=width;
  paint.beginPath();
  paint.moveTo(...a);
  paint.lineTo(...b);
  paint.stroke();
}

function strokes(axis,compact) {
  const {width,dx,dy,threshold,extension}=axis;
  const ink=MapRunwayStrip({width,moving:0,compact:Number(compact)});
  const limits=threshold.map(([x,y],farEnd)=>MapThreshold({x,y,dx,dy,farEnd,extension,barRadius:ink.barRadius}));
  return {axis,ink,limits};
}

function approaches(paint,{axis,ink,limits}) {
  paint.setLineDash([ink.dash,ink.gap]);
  for(const [i,{endX,endY}] of limits.entries()){
    const end=[endX,endY];
    line(paint,axis.threshold[i],end,'#'+style.approachOutline,ink.halo);
    line(paint,axis.threshold[i],end,'#'+style.approach,ink.approach);
  }
  paint.setLineDash([]);
}

function strip(paint,{axis:{pavement,threshold},ink,limits}) {
  line(paint,...pavement,'#'+style.runwayOutline,ink.border);
  line(paint,...pavement,'#'+style.runwayPavement,ink.pavement);
  line(paint,...threshold,'#'+style.runway,ink.strip);
  if(ink.showCenter){
    paint.setLineDash([ink.dash,ink.gap]);
    line(paint,...threshold,'#'+style.runwayCenter,ink.centerWidth);
    paint.setLineDash([]);
  }
  for(const {leftX,leftY,rightX,rightY} of limits){
    const a=[leftX,leftY],b=[rightX,rightY];
    line(paint,a,b,'#'+style.runwayOutline,ink.barBorder);
    line(paint,a,b,'#'+style.runwayThreshold,ink.barWidth);
  }
}

function endNames(paint,axes,width,height,avoid,{nameSize:size,nameOutline}) {
  paint.textAlign='center';
  paint.textBaseline='middle';
  paint.font='bold '+size+'px ui-monospace, monospace';
  paint.fillStyle='#'+style.runwayName;
  paint.lineWidth=nameOutline;
  paint.strokeStyle='#'+style.runwayOutline;
  for(const {threshold:[[ax,ay],[bx,by]],dx,dy,ends,width:stripWidth} of axes){
    for(const [farEnd,name] of ends.entries()){
      for(let index=0;;index++){
        const {u,v,inside,more,radius,spaceX,spaceY}=MapRunwayName({
          ax,ay,bx,by,dx,dy,farEnd,width,height,stripWidth,size,moving:0,index,
        });
        if(inside && !avoid.some(([a,b])=>MapBox({u,v,a,b,dx:spaceX,dy:spaceY,inclusive:0}).overlap)
            && clearOfRunways(u,v,axes,radius)){
          paint.strokeText(name,u,v);
          paint.fillText(name,u,v);
          avoid.push([u,v]);
          break;
        }
        if(!more)break;
      }
    }
  }
}

export function paintRunways(paint,axes,width,height,avoid,compact=false) {
  if (!axes.length) return;
  const plan=axes.map(axis=>strokes(axis,compact));
  paint.save();
  paint.lineCap='butt';
  paint.lineJoin='round';
  for (const row of plan) approaches(paint,row);
  for (const row of plan) strip(paint,row);
  endNames(paint,axes,width,height,[...avoid],plan[0].ink);
  paint.restore();
}

export function mapRunways(grid,layer) {
  if (!layer?.runways.length) return;
  const overlay = document.createElement('canvas');
  overlay.setAttribute('role','img');
  overlay.setAttribute('aria-label',layer.runways.map(r=>r.ends.join('/')).join(', '));
  grid.append(overlay);
  const paint = overlay.getContext('2d');
  return ({axes,marks,tags,landmarks})=>{
    const w=grid.clientWidth,h=grid.clientHeight;
    const {ratio,columns,rows}=OverlayDensity({inspection:0,width:w,height:h,density:devicePixelRatio});
    if (overlay.width!==columns) overlay.width=columns;
    if (overlay.height!==rows) overlay.height=rows;
    paint.setTransform(ratio,0,0,ratio,0,0);
    paint.clearRect(0,0,w,h);
    paintRunways(paint,axes,w,h,[...tags,marks.at(-1),...landmarks.filter(Boolean)]);
  };
}
