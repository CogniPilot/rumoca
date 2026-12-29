// Paint the two calibrated views of a FeedingGround sonar ping.
import {fishScope,fishEcho} from './generated/scene-projections.mjs';
import {fishFinderPanel as panel} from './gui-charts.mjs';

export function fishFinder(canvas){
  const c=canvas.getContext('2d'),views=[fishScope(0),fishScope(1)];
  const labels=[panel.bearing,panel.elevation];
  const {width,height,metres,scaleX,scaleY,packet}=views[0];
  return (echoes,restock,t)=>{
    c.fillStyle=panel.background;c.fillRect(0,0,width,height);
    for(const [side,scope] of views.entries()){
      const {x,y,rotation,arcStart,angle,beamX,portY,beamY,near,middle,far,rx,ry,turn}=scope;
      c.save();c.translate(x,y);if(rotation)c.rotate(rotation);
      c.strokeStyle=panel.grid;c.lineWidth=1;
      for(const r of [near,middle,far]){
        c.beginPath();c.arc(0,0,r,arcStart,angle);c.stroke();
      }
      for(const dy of [portY,beamY]){c.beginPath();c.moveTo(0,0);c.lineTo(beamX,dy);c.stroke();}
      c.fillStyle=panel.echo;
      for(let i=0;echoes&&i<restock.length;i++){
        const k=packet*i;
        const p=fishEcho(side,echoes[k],echoes[k+1],echoes[k+2],echoes[k+3],restock[i],t);
        if(!p.visible)continue;
        c.globalAlpha=p.opacity;
        c.beginPath();c.ellipse(p.ahead,p.offset,rx,ry,0,0,turn);c.fill();
      }
      c.restore();
    }
    c.fillStyle=panel.ink;c.font=panel.font;
    for(const [side,scope] of views.entries())c.fillText(labels[side],scope.labelX,scope.labelY);
    c.fillText(metres+panel.unitLabel,scaleX,scaleY);
  };
}
