// The published jet and fan dimensions set the scale. The photographs set the
// placement and appearance of the surrounding carpentry and equipment.
export const tunnelLayout=Object.freeze({
  approachLength:15,deckHeight:.57,deckWidth:8.15,fanDiameter:3,fanPowerKW:45,
  fanFace:-22.1,honeycombDepth:1,reportedTopSpeedKmh:50,
});

export function buildTunnelShell(t,{box,tube,surface}){
  const layout=tunnelLayout,join=t.sidewallEnd-layout.approachLength;
  const half=t.width/2,deckEdge=layout.deckWidth/2,deckBottom=-layout.deckHeight;
  const front=t.roofEnd,postOffset=3.74,roofTop=t.height+.23;
  const shellBox=(name,at,size,finish,group='shell')=>box(name,at,size,finish,0,group);
  shellBox('Lab slab',[-9,0,deckBottom-.12],[36,16,.24],'concrete');
  shellBox('Raised blue test deck',[(t.sidewallEnd+t.floorEnd)/2,0,deckBottom/2],
    [t.floorEnd-t.sidewallEnd,layout.deckWidth,layout.deckHeight],'floor');
  shellBox('Approach floor',[(join+t.sidewallEnd)/2,0,-.10],[layout.approachLength,t.width,.20],'wall');
  shellBox('Open jet blue canopy',[(t.sidewallEnd+front)/2,0,t.height+.075],
    [front-t.sidewallEnd,2*postOffset,.15],'floor','roof');
  shellBox('Approach ceiling',[(join+t.sidewallEnd)/2,0,t.height+.075],
    [layout.approachLength,t.width+.16,.15],'wall','roof');
  shellBox('Blue fascia',[front,0,t.height+.19],[.18,2*postOffset+.16,.38],'beam','roof');
  shellBox('Raised entrance step',[t.floorEnd+.36,.12,deckBottom+.11],[.72,2.65,.22],'floor');
  surface('Tunnel nameplate',[
    [t.floorEnd+.002,2.22,-.385],[t.floorEnd+.002,-2.22,-.385],
    [t.floorEnd+.002,-2.22,-.133],[t.floorEnd+.002,2.22,-.133],
  ],[[0,2,1],[0,3,2]],'sign','shell');
  for(const side of [-1,1]){
    const y=side*postOffset;
    shellBox('Plywood approach lining',[(join+t.sidewallEnd)/2,side*(half+.045),t.height/2],
      [layout.approachLength,.09,t.height],'wall','approach-wall');
    shellBox('Approach base rail',[(join+t.sidewallEnd)/2,side*(half+.06),-.12],
      [layout.approachLength,.22,.24],'wood');
    for(let i=0;i<7;i++){
      const x=join+.09+i*(layout.approachLength-.18)/6;
      shellBox('Approach timber upright',[x,side*(half+.145),(t.height+deckBottom)/2],
        [.15,.19,t.height-deckBottom],'wood');
    }
    shellBox('Canopy side girder',[(t.sidewallEnd+front)/2,y,t.height+.12],
      [front-t.sidewallEnd,.16,.24],'beam','roof');
    for(const x of [t.sidewallEnd+.07,(t.sidewallEnd+front)/2,front-.03]){
      shellBox('Blue canopy column',[x,y,roofTop/2],[.12,.16,roofTop],'beam');
      shellBox('Column foot plate',[x,y,.011],[.24,.26,.022],'beam');
    }
    const braceFoot=side*(deckEdge+.47),braceDy=y-braceFoot,braceHeight=roofTop+layout.deckHeight;
    box('Splayed canopy brace',[front-.03,(y+braceFoot)/2,(roofTop+deckBottom)/2],
      [.115,.135,Math.hypot(braceDy,braceHeight)],'beam',0,'shell',-Math.atan2(braceDy,braceHeight));
    shellBox('Canopy brace foot plate',[front-.03,braceFoot,deckBottom+.015],[.31,.30,.03],'beam');
    for(const fraction of [.27,.54]){
      const innerSpan=(y-braceFoot)*(1-fraction);
      shellBox('Brace tie',[front-.03,y-innerSpan/2,deckBottom+fraction*braceHeight],
        [.095,Math.abs(innerSpan)+.07,.085],'beam');
    }
  }
  for(const x of [t.sidewallEnd+.07,-2.32,-1.13,.06,1.25,front-.03]){
    shellBox('Canopy timber crossmember',[x,0,t.height+.22],[.14,2*postOffset+.12,.15],'wood','roof');
  }

  // Vertical flexible turning vanes. The pressure benchmark uses the clear jet.
  for(let vane=0;vane<32;vane++){
    const y=(vane-15.5)*t.width/32,points=[],faces=[];
    for(let row=0;row<=12;row++){
      const height=row/12;
      const turn=(-14+25*Math.sqrt(height))*Math.PI/180;
      for(let col=0;col<=4;col++){
        const chord=col/4;
        points.push([t.sidewallEnd-.15-.54*(1-chord),
          y+.54*Math.sin(turn)*chord*chord,t.height*height]);
        addGridFace(faces,row,col,5);
      }
    }
    surface('Flexible turning vane',points,faces,'vane','vanes');
  }
  for(const z of [.32,.78,1.47,2.28,3.13]){
    shellBox('Flow profile bar',[t.sidewallEnd-1.22,0,z],[.085,t.width+.10,.065],'black');
  }
  for(const z of [.035,.74,1.55,2.38,3.46])
    tube('Vane adjustment line',[t.sidewallEnd-.31,-half,z],[t.sidewallEnd-.31,half,z],.006,'cable','vanes');

  buildConditioner(t,join,{box,tube,surface});
}

function addGridFace(faces,row,col,stride){
  if(row===0||col===0)return;
  const next=row*stride+col,prev=next-stride;
  faces.push([prev-1,prev,next],[prev-1,next,next-1]);
}

function buildConditioner(t,join,{box,tube,surface}){
  const {fanFace,fanDiameter,honeycombDepth}=tunnelLayout;
  const radius=fanDiameter/2,hubHeight=1.53,half=t.width/2;
  function ring(name,centerY,centerZ,profile,finish){
    const points=[],faces=[],segments=64;
    for(const [row,[x,r]] of profile.entries())for(let i=0;i<=segments;i++){
      const angle=2*Math.PI*i/segments;
      points.push([x,centerY+r*Math.cos(angle),centerZ+r*Math.sin(angle)]);
      addGridFace(faces,row,i,segments+1);
    }
    surface(name,points,faces,finish,'fans');
  }
  for(const centerY of [-1.72,1.72]){
    ring('Blue fan bellmouth',centerY,hubHeight,[
      [fanFace+.0,1.55],[fanFace+.045,1.64],[fanFace+.18,1.73],
      [fanFace+.46,1.79],[fanFace+1.18,1.70],[fanFace+1.40,1.59],
    ],'housing');
    ring('Pale inlet rim and fan duct',centerY,hubHeight,[
      [fanFace+.22,radius],[fanFace+.0,radius],[fanFace+.0,1.55],
    ],'edge');
    for(const x of [fanFace+.18,fanFace+.46,fanFace+.82,fanFace+1.15]){
      const r=x===fanFace+.18?1.728:x===fanFace+.46?1.792:x===fanFace+.82?1.748:1.704;
      ring('Fan housing circumferential seam',centerY,hubHeight,[[x-.008,r],[x+.008,r]],'beam');
    }
    tube('Fan rotor hub',[fanFace+.41,centerY,hubHeight],[fanFace+.74,centerY,hubHeight],.30,'black','fans');
    for(let blade=0;blade<4;blade++){
      const a0=.76+blade*Math.PI/2,points=[],faces=[];
      for(const [row,[r,sweep,width,pitch]] of [
        [.23,0,.12,.19],[.57,.06,.29,.14],[.98,.13,.41,.09],[1.40,.20,.29,.045],
      ].entries())for(let col=0;col<=4;col++){
        const across=col/4-.5,a=a0+sweep+across*width/r;
        points.push([fanFace+.52+across*pitch-.07*(1-4*across*across),
          centerY+r*Math.cos(a),hubHeight+r*Math.sin(a)]);
        addGridFace(faces,row,col,5);
      }
      surface('Pitched yellow fan blade',points,faces,'blade','fans');
    }
    const meshPoints=[],meshFaces=[];
    for(const angle of [Math.PI/4,-Math.PI/4]){
      const cos=Math.cos(angle),sin=Math.sin(angle);
      for(let i=-32;i<=32;i++){
        const offset=i*.046,length=Math.sqrt(radius**2-offset**2),i0=meshPoints.length;
        for(const [along,across] of [[-1,-1],[1,-1],[1,1],[-1,1]]){
          const d=offset+across*.0015;
          meshPoints.push([fanFace+.065,centerY+along*length*cos-d*sin,hubHeight+along*length*sin+d*cos]);
        }
        meshFaces.push([i0,i0+1,i0+2],[i0,i0+2,i0+3]);
      }
      tube('Diagonal fan guard brace',[fanFace+.074,centerY-radius*cos,hubHeight-radius*sin],
        [fanFace+.074,centerY+radius*cos,hubHeight+radius*sin],.025,'edge','fans');
    }
    surface('Woven fan safety grille',meshPoints,meshFaces,'screen','fans');
  }
  box('Blue fan base',[fanFace+.72,0,-.36],[1.61,7.08,.40],'housing',0,'fans');

  // A shaped transition joins the circular inlets to the rectangular approach.
  const back=fanFace+1.34;
  const face=(name,points,finish,group)=>surface(name,points,[[0,1,2],[0,2,3]],finish,group);
  for(const side of [-1,1]){
    face('Plywood expansion plenum side',[
      [back,side*3.19,-.24],[join,side*half,0],[join,side*half,t.height],[back,side*3.19,3.18],
    ],'wall','approach-wall');
    for(const [a,b] of [[-.24,0],[1.45,1.69],[3.18,t.height]]){
      tube('Expansion plenum timber stringer',[back,side*3.22,a],[join,side*(half+.04),b],.045,'wood','approach-wall');
    }
  }
  // Close the fan end of the transition around the two outlet openings.
  for(const cy of [-1.72,1.72]){
    const points=[],triangles=[],r=1.59;
    for(let i=0;i<=64;i++){
      const a=2*Math.PI*i/64,c=Math.cos(a),s=Math.sin(a);
      const frameY=c>=0?(cy<0?-cy:3.19-cy):(cy<0?3.19+cy:cy);
      const frameZ=s>=0?3.18-hubHeight:hubHeight+.24;
      const reach=Math.min(frameY/Math.max(1e-8,Math.abs(c)),frameZ/Math.max(1e-8,Math.abs(s)));
      points.push([back,cy+r*c,hubHeight+r*s],[back,cy+reach*c,hubHeight+reach*s]);
      if(i)triangles.push([2*i-2,2*i-1,2*i],[2*i,2*i-1,2*i+1]);
    }
    surface('Fan outlet bulkhead',points,triangles,'wall','approach-wall');
  }
  face('Expansion plenum floor',[[back,-3.19,-.24],[back,3.19,-.24],[join,half,0],[join,-half,0]],'wall','shell');
  face('Expansion plenum ceiling',[[back,-3.19,3.18],[back,3.19,3.18],[join,half,t.height],[join,-half,t.height]],'wall','roof');

  // Render the documented straightener depth as a bank of open honeycomb cells.
  // Display pitch represents the hardware photographically; exact cell pitch is unknown.
  const inlet=join-.03,outlet=inlet+honeycombDepth;
  const points=[],faces=[],cell=.093,dy=Math.sqrt(3)*cell;
  for(let row=0;row<24;row++)for(let col=0;col<43;col++){
    const y=(col-21+.5*(row%2))*dy,z=.10+1.5*cell*row;
    if(Math.abs(y)+dy/2>half||z+cell>t.height)continue;
    const start=points.length;
    for(const x of [inlet,outlet])for(let j=0;j<6;j++){
      const a=Math.PI*(j+.5)/3;
      points.push([x,y+cell*Math.cos(a),z+cell*Math.sin(a)]);
    }
    for(let j=0;j<6;j++){
      const a=start+j,b=start+(j+1)%6;
      faces.push([a,b,b+6],[a,b+6,a+6]);
    }
  }
  surface('Honeycomb straightener',points,faces,'screen','conditioning');
  for(const x of [outlet+.28,outlet+.69]){
    const vertices=[],triangles=[];
    for(let row=0;row<=70;row++){
      const z=t.height*row/70,i=vertices.length;
      vertices.push([x,-half,z],[x,half,z],[x,half,z+.002],[x,-half,z+.002]);
      triangles.push([i,i+1,i+2],[i,i+2,i+3]);
    }
    for(let col=0;col<=140;col++){
      const y=-half+t.width*col/140,i=vertices.length;
      vertices.push([x,y,0],[x,y+.002,0],[x,y+.002,t.height],[x,y,t.height]);
      triangles.push([i,i+1,i+2],[i,i+2,i+3]);
    }
    surface('Flow-conditioning mesh screen',vertices,triangles,'screen','conditioning');
  }
}
