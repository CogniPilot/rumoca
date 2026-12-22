import {registerModelContacts,visitNearbyModelContacts} from './model-contacts.mjs';
import {towelOrigin,towelRise,towelWidth,towelLength,towelColumns,towelRows,towelPositions,towelYaw} from './boardwalk-towel.mjs';
import {mistCloud} from './whale-effects.mjs';
import {showInLowWaterCapture} from './render-layers.mjs';
import {loadCocktail,cocktailScale} from './microduck-cocktail.mjs';

function place(T,parent,geometry,material,x=0,y=0,z=0){
  const mesh=new T.Mesh(geometry,material);
  mesh.position.set(x,y,z);
  parent.add(mesh);
  return mesh;
}

function orangeFlesh(T){
  const canvas=document.createElement('canvas');canvas.width=canvas.height=192;
  const ctx=canvas.getContext('2d');ctx.translate(96,96);
  ctx.fillStyle='#e98525';ctx.fillRect(-96,-96,192,192);
  ctx.beginPath();ctx.arc(0,0,91,0,Math.PI*2);ctx.fillStyle='#fff0c5';ctx.fill();
  ctx.beginPath();ctx.arc(0,0,85,0,Math.PI*2);ctx.fillStyle='#f7a04d';ctx.fill();ctx.save();ctx.clip();
  for(let i=0;i<660;i++){
    const angle=i*2.39996,radius=84*Math.sqrt((i*.61803399)%1);
    ctx.fillStyle=i%3?'#ffce7b88':'#d9772266';ctx.beginPath();
    ctx.ellipse(radius*Math.cos(angle),radius*Math.sin(angle),1.0+1.2*((i*.71)%1),.68,angle,0,Math.PI*2);ctx.fill();
  }
  ctx.strokeStyle='#ffefd0';ctx.lineWidth=2.4;ctx.beginPath();
  for(let i=0;i<10;i++){
    const angle=(i+.11*Math.sin(2*i))*2*Math.PI/10;
    ctx.moveTo(0,0);ctx.lineTo(86*Math.cos(angle),86*Math.sin(angle));
  }
  ctx.stroke();ctx.restore();
  const texture=new T.CanvasTexture(canvas);texture.colorSpace=T.SRGBColorSpace;texture.anisotropy=4;
  return texture;
}

function paperCanopy(T,glass,standard){
  const paperUrl=new URL('./assets/island/cocktail-umbrella.png',import.meta.url);
  paperUrl.search=new URL(import.meta.url).search;
  const texture=new T.TextureLoader().load(paperUrl.href);texture.colorSpace=T.SRGBColorSpace;texture.anisotropy=4;
  const umbrella=new T.Group();umbrella.position.set(.016,-.019,.243);glass.add(umbrella);
  const stem=place(T,umbrella,new T.CylinderGeometry(.0011,.0011,.101,8),standard(0xa26b3f),0,.007,-.05);
  stem.rotation.x=Math.PI/2+.13;
  const canopy=new T.Group();canopy.rotation.set(Math.PI/2,.24,-.16);umbrella.add(canopy);
  const radius=.039,height=.018,facets=12,geometry=new T.ConeGeometry(radius,height,facets,1,true);
  const vertices=geometry.attributes.position,uv=geometry.attributes.uv;
  for(let i=0;i<vertices.count;i++)uv.setXY(i,.5+.49*vertices.getX(i)/radius,.5+.49*vertices.getZ(i)/radius);
  place(T,canopy,geometry,new T.MeshStandardMaterial({map:texture,side:T.DoubleSide,roughness:.92,flatShading:true}));
  const ribs=[];
  for(let i=0;i<facets;i++){
    const a=i*Math.PI*2/facets;
    ribs.push(0,height/2-.0006,0,radius*Math.sin(a),-height/2-.0004,radius*Math.cos(a));
  }
  const ribGeometry=new T.BufferGeometry();ribGeometry.setAttribute('position',new T.Float32BufferAttribute(ribs,3));
  canopy.add(new T.LineSegments(ribGeometry,new T.LineBasicMaterial({color:0xad7c43,transparent:true,opacity:.65})));
  place(T,canopy,new T.SphereGeometry(.0018,8,6),standard(0xe9dbbb),0,height/2,0);
  return umbrella;
}

function towel(T,parent,origin,z){
  const {x,y}=origin,width=towelWidth,length=towelLength;
  const cloth=document.createElement('canvas');cloth.width=1024;cloth.height=Math.round(cloth.width*length/width);
  const {width:printWidth,height:printHeight}=cloth;
  const ctx=cloth.getContext('2d'),texture=new T.CanvasTexture(cloth);
  texture.colorSpace=T.SRGBColorSpace;texture.anisotropy=4;
  function paint(logo){
    ctx.fillStyle='#f8f0da';ctx.fillRect(0,0,printWidth,printHeight);
    for(const [offset,size,color] of [[0,54,'#138bb0'],[41,8,'#ee906b'],[65,39,'#5bbdcd'],[104,6,'#85d0d8']]){
      ctx.fillStyle=color;
      ctx.fillRect(offset,0,size,printHeight);
      ctx.fillRect(printWidth-offset-size,0,size,printHeight);
    }
    if(logo){
      const symbolHeight=504,logoWidth=742,logoHeight=logoWidth*symbolHeight/logo.naturalWidth;
      ctx.drawImage(logo,0,0,logo.naturalWidth,symbolHeight,
        (printWidth-logoWidth)/2,(printHeight-logoHeight)/2,logoWidth,logoHeight);
    }
    // Printed dyes share the same loop pile. The end bands have a tighter ribbed weave.
    const pixels=ctx.getImageData(0,0,printWidth,printHeight),rgba=pixels.data;
    let seed=851;
    for(let py=0;py<printHeight;py++)for(let px=0;px<printWidth;px++){
      seed=(Math.imul(seed,1664525)+1013904223)>>>0;
      const edge=Math.min(px,printWidth-1-px);
      const thread=edge<72?(px%4<2?.025:-.025):(((px+(py>>1))%3)-1)*.013;
      const shade=1+thread+(seed/4294967296-.5)*.092;
      const offset=4*(py*printWidth+px);
      for(let c=0;c<3;c++)rgba[offset+c]*=shade;
    }
    ctx.putImageData(pixels,0,0);
    // Paired rows of hemstitching across the ribbed dobby bands at both ends.
    for(const x of [11,16,printWidth-16,printWidth-11]){
      ctx.fillStyle='rgba(255,255,241,.50)';ctx.fillRect(x,0,1,printHeight);
      ctx.fillStyle='rgba(68,69,48,.35)';
      for(let y=1;y<printHeight;y+=4)ctx.fillRect(x+1,y,1,2);
    }
    ctx.strokeStyle='#897f6370';ctx.lineWidth=1;ctx.setLineDash([3,3]);
    for(const inset of [4,7])ctx.strokeRect(inset,inset,printWidth-2*inset,printHeight-2*inset);
    texture.needsUpdate=true;
  }
  paint();
  const image=new Image(),url=new URL('./assets/island/cognipilot-logo.png',import.meta.url);
  url.search=new URL(import.meta.url).search;
  image.onload=()=>paint(image);image.src=url.href;
  const group=new T.Group();group.position.set(x,y,z);group.rotation.z=towelYaw;parent.add(group);
  group.name='CogniPilot beach towel';
  const geometry=new T.PlaneGeometry(width,length,towelColumns,towelRows),p=geometry.attributes.position;
  p.array.set(towelPositions);
  geometry.computeVertexNormals();
  // Cotton nap catches the light differently on the two sides of each wrinkle.
  // Keep this low-frequency cue legible when the fine weave is mipmapped away.
  const normals=geometry.attributes.normal,tones=new Float32Array(3*p.count);
  for(let i=0;i<p.count;i++){
    const fold=normals.getX(i)*.78+normals.getY(i)*.55;
    const tone=T.MathUtils.clamp(.95+1.4*fold,.78,1.06);
    tones.set([tone,tone,tone],3*i);
  }
  geometry.setAttribute('color',new T.BufferAttribute(tones,3));
  const pile=document.createElement('canvas');pile.width=pile.height=64;
  const yarn=pile.getContext('2d');
  yarn.fillStyle='#808080';yarn.fillRect(0,0,64,64);
  for(let row=-1;row<17;row++)for(let col=-1;col<17;col++){
    const x=4*col+2*(row&1),y=4*row;
    yarn.fillStyle='#575757';yarn.fillRect(x,y+1,3,2);
    yarn.fillStyle='#bcbcbc';yarn.fillRect(x,y,2,2);
  }
  const relief=new T.CanvasTexture(pile);
  relief.wrapS=relief.wrapT=T.RepeatWrapping;relief.repeat.set(width/.032,length/.032);
  relief.anisotropy=4;
  const towelMesh=place(T,group,geometry,new T.MeshStandardMaterial({map:texture,vertexColors:true,bumpMap:relief,bumpScale:.00035,roughness:1,side:T.DoubleSide}));
  towelMesh.receiveShadow=true;
  return (px,py)=>z+towelRise(origin,px,py);
}

function floorSpill(T,parent,clothHeight){
  const material=new T.MeshPhysicalMaterial({vertexColors:true,transparent:true,opacity:.72,
    roughness:.32,clearcoat:.32,clearcoatRoughness:.24,depthWrite:false});
  const patches=[[0,0,1,.3],[.61,-1.06,.10,1.7],[-.43,.90,.12,3.1],[.25,-1.32,.064,.4]]
    .map(([dx,dy,size,phase],index)=>{
      const geometry=new T.RingGeometry(0,1,index?20:64,index?5:8);
      const p=geometry.attributes.position,rest=Float32Array.from(p.array),rgba=[];
      const amber=new T.Color(0xcf6927),deep=new T.Color(0xb14c20),color=new T.Color();
      for(let i=0;i<p.count;i++){
        const x=p.getX(i),y=p.getY(i),angle=Math.atan2(y,x),radius=Math.hypot(x,y);
        const contour=.80+.15*Math.sin(3*angle+phase)+.12*Math.cos(5*angle-.63)+.063*Math.sin(9*angle+phase);
        rest[3*i]=x*contour*.87;rest[3*i+1]=y*contour*1.16;
        color.copy(amber).lerp(deep,.48+.22*Math.sin(6*x+3*y));
        rgba.push(color.r,color.g,color.b,1-T.MathUtils.smoothstep(radius,.80,1)*.94);
      }
      geometry.setAttribute('color',new T.Float32BufferAttribute(rgba,4));
      p.setUsage(T.DynamicDrawUsage);
      const mesh=place(T,parent,geometry,material);
      mesh.name=index?'Cocktail spill drop':'Cocktail spill puddle';
      mesh.visible=false;
      return {mesh,p,rest,dx,dy,size};
    });
  let prior;
  return values=>{
    const [x,y,z,fraction]=values;
    if(prior&&(fraction<.015&&prior[3]<.015||values.every((value,i)=>Math.abs(value-prior[i])<.0001)))return;
    prior=values;
    const radius=.15*cocktailScale*Math.sqrt(fraction);
    patches.forEach(({mesh,p,rest,dx,dy,size},i)=>{
      mesh.visible=fraction>(i?.21+i*.08:.015);
      if(!mesh.visible)return;
      mesh.position.set(x+radius*dx,y+radius*dy,z);
      const scale=radius*size;
      for(let j=0;j<p.count;j++){
        const px=rest[3*j]*scale,py=rest[3*j+1]*scale;
        const top=Math.max(z,clothHeight(mesh.position.x+px,mesh.position.y+py));
        p.setXYZ(j,px,py,top-z+.002);
      }
      p.needsUpdate=true;mesh.geometry.computeBoundingSphere();
    });
  };
}

function cocktail(T,parent,x,y,z,mouthHeight,clothHeight){
  const pose=new T.Group(),glass=new T.Group();
  pose.position.set(x,y,z);pose.name='Tropical cocktail with straw';parent.add(pose);
  glass.scale.setScalar(cocktailScale);pose.add(glass);
  const shell=new T.MeshPhongMaterial({color:0xe1f5f7,specular:0xffffff,shininess:140,transparent:true,opacity:.24,depthWrite:false});
  const thickGlass=shell.clone();thickGlass.opacity=.48;
  const standard=(color,roughness=.64)=>new T.MeshStandardMaterial({color,roughness});
  function lathe(profile,material){
    const mesh=place(T,glass,new T.LatheGeometry(profile.map(p=>new T.Vector2(...p)),32),material);
    mesh.rotation.x=Math.PI/2;
    return mesh;
  }
  // The foot is a separate thick casting and its underside clears the deck.
  lathe([[0,.0014],[.029,.0014],[.033,.0022],[.034,.0044],[.032,.0065],[.010,.009],[.006,.023],[.007,.026],[0,.027]],thickGlass);
  lathe([[0,.025],[.008,.027],[.020,.035],[.029,.057],
    [.028,.088],[.026,.107],[.032,.132],[.039,.159],[.040,.163],[.038,.164],[.036,.159],[.030,.132],
    [.024,.107],[.026,.088],[.027,.057],[.018,.037],[0,.033]],shell);
  const drink=lathe([[0,.039],[.016,.041],[.025,.059],[.024,.093],[.024,.108],[.029,.131],[0,.132]],
    new T.MeshStandardMaterial({roughness:.24,vertexColors:true}));
  drink.name='Cocktail liquid';
  const liquid=drink.geometry.attributes.position,colors=[];
  const red=new T.Color(0xd74720),amber=new T.Color(0xff9d43),shade=new T.Color();
  for(let i=0;i<liquid.count;i++){
    shade.copy(red).lerp(amber,T.MathUtils.clamp((liquid.getY(i)-.05)/.085,0,1));
    colors.push(shade.r,shade.g,shade.b);
  }
  drink.geometry.setAttribute('color',new T.Float32BufferAttribute(colors,3));
  place(T,glass,new T.TorusGeometry(.0388,.0011,5,40),shell,0,0,.163);
  const outline=new T.Shape();outline.moveTo(-.004,-.006);outline.lineTo(.004,-.006);outline.quadraticCurveTo(.006,-.006,.006,-.004);
  outline.lineTo(.006,.004);outline.quadraticCurveTo(.006,.006,.004,.006);outline.lineTo(-.004,.006);
  outline.quadraticCurveTo(-.006,.006,-.006,.004);outline.lineTo(-.006,-.004);outline.quadraticCurveTo(-.006,-.006,-.004,-.006);
  const cubeGeometry=new T.ExtrudeGeometry(outline,{depth:.010,curveSegments:3,bevelEnabled:true,bevelSize:.0022,bevelThickness:.0025,bevelSegments:3});
  cubeGeometry.center();
  const ice=new T.MeshPhysicalMaterial({color:0xe7f2f8,roughness:.25,transparent:true,opacity:.68,clearcoat:1,clearcoatRoughness:.15});
  const cubes=[[-.013,.004,.137,.38],[.006,-.013,.140,.71],[.012,.013,.138,1.34]].map(([cx,cy,cz,spin])=>{
    const mesh=place(T,glass,cubeGeometry,ice,cx,cy,cz);
    mesh.scale.set(1,.88+.11*spin,1.05-.1*spin);
    return {mesh,cx,cy,cz,spin};
  });
  const flesh=new T.MeshStandardMaterial({map:orangeFlesh(T),roughness:.39});
  place(T,glass,new T.CylinderGeometry(.025,.025,.004,32),[standard(0xed852c),flesh,flesh],.033,-.013,.164).rotation.z=-.26;
  place(T,glass,new T.SphereGeometry(.008,16,11),standard(0xa40c24,.18),.034,-.012,.189);
  const cherryStem=new T.CatmullRomCurve3([new T.Vector3(.034,-.012,.194),new T.Vector3(.035,-.011,.204),
    new T.Vector3(.040,-.009,.211),new T.Vector3(.047,-.007,.213)]);
  place(T,glass,new T.TubeGeometry(cherryStem,10,.00085,6,false),standard(0x59512a,.50));
  const strawPath=new T.CatmullRomCurve3([new T.Vector3(-.010,.004,.077),new T.Vector3(-.013,.005,.158),
    new T.Vector3(-.014,.011,mouthHeight-.028),new T.Vector3(-.025,.048,mouthHeight)]);
  place(T,glass,new T.TubeGeometry(strawPath,16,.0025,7,false),standard(0xf4499e,.37)).name='Cocktail straw';
  const umbrella=paperCanopy(T,glass,standard),pieces=[...cubes.map(cube=>cube.mesh),umbrella];
  const stream=place(T,parent,new T.CylinderGeometry(.004,.010,1,9),
    new T.MeshStandardMaterial({color:0xffa552,transparent:true,opacity:.58,roughness:.25}));
  const drawSpill=floorSpill(T,parent,clothHeight);
  stream.visible=false;
  const spillDirection=new T.Vector3(),vertical=new T.Vector3(0,1,0);
  const rest=Float32Array.from(liquid.array);liquid.setUsage(T.DynamicDrawUsage);
  function ripple(x,y,time){return .0013*Math.sin(77*x+35*y+1.6*time)+.0007*Math.sin(45*x-94*y-1.1*time);}
  function draw(time,frame){
    const fraction=frame?.liquidFraction??1;
    drink.visible=fraction>.006;
    for(let i=0;i<liquid.count;i++){
      const x=rest[3*i],y=rest[3*i+1],z=rest[3*i+2],surface=T.MathUtils.smoothstep(y,.112,.132);
      const height=.041+(y-.041)*fraction;
      const radius=Math.min(1,(.015+.28*Math.max(0,height-.039))/Math.max(.0001,Math.hypot(x,z)));
      liquid.setXYZ(i,x*radius,height+surface*ripple(x,z,time)*fraction,z*radius);
    }
    liquid.needsUpdate=true;drink.geometry.computeVertexNormals();
    for(const {mesh,cx,cy,cz,spin} of cubes){
      if(mesh.parent!==glass)continue;
      const phase=1.2*time+spin;
      mesh.position.set(cx+.0010*Math.sin(phase),cy+.0006*Math.cos(phase),cz+ripple(cx,-cy,time));
      mesh.rotation.set(.55*spin+.11*Math.sin(phase),.4*spin+.09*Math.cos(phase),spin+.08*Math.sin(phase*.5));
    }
    if(!frame)return;
    const [w,qx,qy,qz]=frame.quaternion;
    pose.position.fromArray(frame.position);pose.quaternion.set(qx,qy,qz,w);
    for(let i=0;i<pieces.length;i++){
      const k=i*7,piece=pieces[i];
      if(frame.pieces[k+6]<.5)continue;
      if(piece.parent!==parent){parent.add(piece);piece.scale.multiplyScalar(cocktailScale);}
      piece.position.fromArray(frame.pieces,k);
      piece.rotation.set(frame.pieces[k+3],frame.pieces[k+4],frame.pieces[k+5],'ZYX');
    }
    stream.visible=frame.spill[6]>.012;
    if(stream.visible){
      const length=Math.min(.18,.032+.13*spillDirection.fromArray(frame.spill,3).length());
      spillDirection.normalize();
      stream.position.fromArray(frame.spill).addScaledVector(spillDirection,length*.5);
      stream.quaternion.setFromUnitVectors(vertical,spillDirection);
      stream.scale.setScalar(cocktailScale*Math.min(1,Math.sqrt(frame.spill[6])));stream.scale.y=length;
    }
    drawSpill(frame.puddle);
  }
  let axes;
  function capsuleAxes(shapes){
    if(!shapes)return;
    if(!axes){
      axes=new Float32Array(7*shapes.capsules.length/3);
      for(let i=0;i<shapes.capsules.length;i+=3){
        const [radius,half,center]=shapes.capsules.slice(i,i+3);
        axes.set([0,0,center-half,0,0,center+half,radius],7*i/3);
      }
    }
    return axes;
  }
  function colliders(painter,shapes){
    if(!shapes)return;
    pose.updateWorldMatrix(true,false);
    painter.rigCapsules(pose,capsuleAxes(shapes),'#ffc067');
    for(let i=0;i<shapes.foot.length;i+=4)painter.sphere(pose,shapes.foot.slice(i,i+3),shapes.foot[i+3],'#ffc067');
    painter.points(pose,shapes.lip,'#ffc067');
    for(const [i,piece] of pieces.entries()){
      piece.updateWorldMatrix(true,false);
      const center=new T.Vector3().setFromMatrixPosition(piece.matrixWorld).toArray();
      painter.sphere(null,center,shapes.pieces[i],'#81e9d6');
    }
  }
  return {draw,colliders,glass:pose,capsuleAxes};
}

function tikiBurner(T,torch,height,metal,wickMaterial,cane){
  const profile=[[0,-.193],[.023,-.193],[.026,-.159],[.039,-.058],[.041,-.050],
    [.033,-.039],[.031,-.036],[.032,-.034],[.032,-.032],[.030,-.031],
    [.031,-.029],[.031,-.027],[.029,-.025],[.014,-.024],[.012,-.022],
    [.012,-.012],[.010,-.010],[.005,-.010],[.005,-.016]];
  const reservoir=place(T,torch,new T.LatheGeometry(profile.map(p=>new T.Vector2(...p)),32),metal,0,0,height);
  reservoir.rotation.x=Math.PI/2;
  reservoir.name='Threaded tiki torch fuel cap and wick collar';

  const ribs=10;
  for(let i=0;i<ribs;i++){
    const a=i*2*Math.PI/ribs;
    const slat=place(T,torch,new T.BoxGeometry(.011,.006,.18),cane,.035*Math.cos(a),.035*Math.sin(a),height-.139);
    slat.rotation.set(-.155*Math.sin(a),.155*Math.cos(a),a+Math.PI/2);
  }
  const stripVertices=[],stripIndices=[],segments=80;
  for(let row=0;row<6;row++){
    const offset=stripVertices.length/3,z=-.061-row*.017;
    for(let i=0;i<=segments;i++){
      const a=i*2*Math.PI/segments;
      const radius=.045-row*.0024+.0045*Math.cos(ribs/2*a+row*Math.PI);
      const center=height+z+.0015*Math.sin(4*a+row);
      stripVertices.push(radius*Math.cos(a),radius*Math.sin(a),center-.0075,
        radius*Math.cos(a),radius*Math.sin(a),center+.0075);
      if(i){
        const start=offset+2*(i-1);
        stripIndices.push(start,start+2,start+1,start+1,start+2,start+3);
      }
    }
  }
  const strips=new T.BufferGeometry();
  strips.setAttribute('position',new T.Float32BufferAttribute(stripVertices,3));
  strips.setIndex(stripIndices);strips.computeVertexNormals();
  place(T,torch,strips,cane).name='Woven bamboo burner basket';

  const wick=new T.Group();wick.position.z=height;wick.name='Charred braided wick';torch.add(wick);
  const wickAxis=new T.CatmullRomCurve3([
    new T.Vector3(0,0,-.014),new T.Vector3(.0006,.0003,-.007),new T.Vector3(.002,.0002,.002),
  ]);
  place(T,wick,new T.TubeGeometry(wickAxis,7,.0037,8,false),wickMaterial);
  for(let i=0;i<6;i++){
    const points=[];
    for(let j=0;j<=4;j++){
      const t=j/4,a=(i/6+.52*t)*2*Math.PI;
      const radius=.0028+.0015*t**3;
      points.push(new T.Vector3(.002*t*t+radius*Math.cos(a),radius*Math.sin(a),-.014+t*(.016+.002*Math.sin(i*2.4))));
    }
    place(T,wick,new T.TubeGeometry(new T.CatmullRomCurve3(points),7,.00078,5,false),wickMaterial);
  }
}

function tikiFlame(T,parent,geometry,x,y,z,phase){
  const material=new T.ShaderMaterial({transparent:true,depthWrite:false,side:T.DoubleSide,
    uniforms:{time:{value:0},phase:{value:phase},lean:{value:new T.Vector2()}},
    vertexShader:`
      uniform vec2 lean;
      varying vec2 flameUv;
      void main(){
        flameUv=uv;
        vec3 root=(modelMatrix*vec4(0.,0.,0.,1.)).xyz;
        vec2 eye=cameraPosition.xy-root.xy;
        vec2 right=length(eye)>.001?normalize(vec2(eye.y,-eye.x)):vec2(1.,0.);
        vec3 world=root+vec3(position.x*right+lean*uv.y*uv.y,.18*uv.y);
        gl_Position=projectionMatrix*viewMatrix*vec4(world,1.);
      }`,
    fragmentShader:`
      uniform float time,phase;
      varying vec2 flameUv;
      void main(){
        float t=time+phase;
        float tip=.87+.088*sin(14.*t)+.038*sin(33.*t+.4);
        float h=flameUv.y/tip;
        float center=.5+.054*h*sin(11.*t-3.*h)+.062*h*h*sin(17.*t-5.*h);
        float width=.032*max(0.,1.-h)+.21*pow(max(0.,sin(3.14159*clamp(h,0.,1.))),.85)*(1.-.54*h);
        float edge=abs(flameUv.x-center)/max(.003,width);
        float alpha=(1.-smoothstep(.74,1.18,edge))*smoothstep(0.,.036,h)*(1.-smoothstep(.90,1.01,h));
        if(alpha<.008)discard;
        float heat=(1.-smoothstep(.22,.86,edge))*smoothstep(.04,.25,h)*(1.-smoothstep(.63,.99,h));
        vec3 color=mix(vec3(1.35,.09,.005),vec3(3.5,2.75,1.35),heat);
        color=mix(vec3(.23,.11,.36),color,smoothstep(.0,.07,h));
        gl_FragColor=vec4(color,alpha*.95);
        #include <tonemapping_fragment>
        #include <colorspace_fragment>
      }`});
  const mesh=place(T,parent,geometry,material,x+.002,y,z-.004);mesh.name='Tiki torch wick flame';
  return mesh;
}

export function boardwalkProps(T,scene,site,deck,ground,floor,onGlassImpact){
  const group=new T.Group();group.name='Island boardwalk accessories';scene.add(group);
  const deckCenter=new T.Vector3(site.x,site.y,deck);
  const clothHeight=towel(T,group,towelOrigin(site),deck);
  const glassStart=[site.x+.33,site.y+.35,deck];
  const drink=cocktail(T,group,...glassStart,.235,clothHeight);
  const simulation=loadCocktail(glassStart,floor,onGlassImpact);
  const glass=drink.glass;
  const unregister=registerModelContacts(scene,glass,{frame:glass,center:glass.position,radius:.22*cocktailScale,
    capsules:()=>drink.capsuleAxes(simulation.shapes),spheres:()=>simulation.shapes?.foot});
  const neighbors=new Map();
  const cane=new T.MeshStandardMaterial({color:0xa47f48,roughness:.84});
  const binding=new T.MeshStandardMaterial({color:0x62482d,roughness:.94});
  const burner=new T.MeshStandardMaterial({color:0x33312d,metalness:.40,roughness:.62});
  const wick=new T.MeshStandardMaterial({color:0x33251b,roughness:.94});
  const flameGeometry=new T.PlaneGeometry(.15,.18,1,8);
  flameGeometry.boundingSphere=new T.Sphere(new T.Vector3(0,0,.09),.19);
  const torches=[];
  for(const [dx,dy] of [[-3.1,2.25],[8.95,2.25]]){
    const x=site.x+dx,y=site.y+dy,bottom=ground(x,y)-.055,height=deck+.88-bottom;
    const torch=new T.Group();torch.name='Bamboo tiki torch';torch.position.set(x,y,bottom);group.add(torch);
    const shaft=place(T,torch,new T.CylinderGeometry(.018,.023,height-.13,10),cane,0,0,(height-.13)/2);
    shaft.rotation.x=Math.PI/2;
    for(const ring of [.24,.54,.86,1.13]){
      if(ring<height-.21)place(T,torch,new T.TorusGeometry(.019,.0035,5,16),binding,0,0,ring);
    }
    tikiBurner(T,torch,height,burner,wick,cane);
    const z=bottom+height,flame=tikiFlame(T,group,flameGeometry,x,y,z,torches.length*1.87);
    const light=new T.PointLight(0xff8229,.38,.95,2);
    light.position.set(x,y,z+.074);group.add(light);
    torches.push({x,y,z,flame,light});
  }
  group.traverse(showInLowWaterCapture);
  const smokeCount=26,smokeLife=2.3;
  const smoke=mistCloud(T,scene,'Tiki smoke',torches.length*smokeCount,0x778081);
  const smokeData=new Float32Array(torches.length*smokeCount*5);
  let cocktailTime;
  return {colliders(painter,eye){
    if(eye.distanceToSquared(deckCenter)<64)drink.colliders(painter,simulation.shapes);
  },draw(time,wind,eye){
    const visible=Math.hypot(eye.x-site.x,eye.y-site.y)<80;
    if(time!==cocktailTime){
      neighbors.clear();
      visitNearbyModelContacts(scene,glass,glass.position,.25*cocktailScale,(body,source)=>neighbors.set(body,source));
      if(neighbors.size||eye.distanceToSquared(deckCenter)<36)drink.draw(time,simulation.advance(time,neighbors));
      cocktailTime=time;
    }
    smoke.mesh.visible=visible;
    const windX=Math.tanh(wind[0]*.17),windY=Math.tanh(wind[1]*.17);
    torches.forEach(({x,y,z,flame,light},torch)=>{
      flame.visible=visible;
      light.intensity=visible?.38+.09*Math.sin(17*time+torch)+.05*Math.sin(31*time-torch):0;
      if(!visible)return;
      flame.material.uniforms.time.value=time;
      flame.material.uniforms.lean.value.set(.072*windX,.072*windY);
      for(let i=0;i<smokeCount;i++){
        const j=5*(torch*smokeCount+i),seed=(i+1)*2.39996+torch*1.87;
        const cycle=(time/smokeLife+i/smokeCount+.17*torch)%1,age=cycle*smokeLife,sway=.016+.052*age;
        smokeData[j]=x+sway*Math.sin(seed+age*2.4)+windX*(.052+.48*age);
        smokeData[j+1]=y+sway*Math.cos(seed-age*1.6)+windY*(.052+.48*age);
        smokeData[j+2]=z+.125+.32*age+.011*Math.sin(seed+time*8);
        smokeData[j+3]=.041+.15*cycle;
        smokeData[j+4]=.26*Math.min(1,7*cycle)*(1-cycle)**1.7;
      }
    });
    if(visible)smoke.update(smokeData);
  },dispose(){
    unregister();simulation.close();
    smoke.dispose();
    group.removeFromParent();
    const materials=new Set();group.traverse(object=>{
      object.geometry?.dispose();if(object.material)materials.add(object.material);
    });
    for(const material of materials){
      for(const surface of Array.isArray(material)?material:[material]){surface.map?.dispose();surface.bumpMap?.dispose();surface.dispose();}
    }
  }};
}
