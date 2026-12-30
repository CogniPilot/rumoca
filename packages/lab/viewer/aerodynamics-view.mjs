// Draw solver output in a right-handed frame with +Z up.
// A producer supplies surfaces, point loads, and optional ordered vortex rings.
export function createAerodynamicsView(T){
  const group=new T.Group();
  const surface=new T.MeshBasicMaterial({side:T.DoubleSide,vertexColors:true,transparent:true,opacity:.92,toneMapped:false});
  const edges=new T.LineBasicMaterial({color:0x112b35,transparent:true,opacity:.65});
  const vortices=new T.LineBasicMaterial({vertexColors:true,transparent:true,opacity:.94});
  const positive=new T.Color(0xffa04f),negative=new T.Color(0x48c7ff),neutral=new T.Color(0xd1e5df);
  function appendColor(target,value,scale){
    const color=neutral.clone().lerp(value<0?negative:positive,Math.min(1,Math.abs(value)/scale));
    target.push(color.r,color.g,color.b);
  }

  function lines(points,material,colors){
    const geometry=new T.BufferGeometry();
    geometry.setAttribute('position',new T.Float32BufferAttribute(points,3));
    if(colors)geometry.setAttribute('color',new T.Float32BufferAttribute(colors,3));
    group.add(new T.LineSegments(geometry,material));
  }

  function refresh(frame,{showWake=true,showMesh=true,surfaceScale=1,wakeScale=surfaceScale}={}){
    for(const previous of [...group.children]){
      group.remove(previous);
      previous.geometry.dispose();
    }
    const ringSegments=[],ringColor=[];
    const addRing=(points,value,close=true)=>{
      const end=close?points.length:points.length-1;
      for(let i=0;i<end;i++){
        ringSegments.push(...points[i],...points[(i+1)%points.length]);
        appendColor(ringColor,value,wakeScale);appendColor(ringColor,value,wakeScale);
      }
    };
    const panelEdges=[],positions=[],color=[];
    for(const {points,value} of frame.panels){
      for(let face=1;face<points.length-1;face++)for(const i of [0,face,face+1]){
        positions.push(...points[i]);appendColor(color,value,surfaceScale);
      }
      if(showMesh)for(let i=0;i<points.length;i++)panelEdges.push(...points[i],...points[(i+1)%points.length]);
    }
    const geometry=new T.BufferGeometry();
    geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
    geometry.setAttribute('color',new T.Float32BufferAttribute(color,3));
    geometry.computeVertexNormals();
    group.add(new T.Mesh(geometry,surface));
    if(panelEdges.length)lines(panelEdges,edges);
    if(showWake)for(const {points,value,close} of frame.wake)addRing(points,value,close);
    if(ringSegments.length)lines(ringSegments,vortices,ringColor);
  }
  return {group,refresh};
}

// All solvers use the same physical grid and color reference on a slice.
export function createAerodynamicsSlice(T){
  const geometry=new T.BufferGeometry();
  const material=new T.MeshBasicMaterial({side:T.DoubleSide,vertexColors:true,
    transparent:true,opacity:.85,depthWrite:false,toneMapped:false});
  const mesh=new T.Mesh(geometry,material);
  const low=new T.Color(0x359ae9),high=new T.Color(0xf08744),neutral=new T.Color(0x364c58);
  const color=new T.Color();
  mesh.visible=false;
  // Draw the translucent section behind the sail surfaces.
  mesh.renderOrder=-1;
  function update(volume,level,field){
    mesh.visible=Boolean(volume&&field!=='off');
    if(!mesh.visible)return;
    const {nx,ny,x0,y0,z0,dx,dy,dz}=volume.grid;
    const plane=volume.planes[level],positions=[],colors=[],indices=[];
    if(!plane){mesh.visible=false;return;}
    for(let j=0;j<ny;j++)for(let i=0;i<nx;i++){
      const node=j*nx+i,sample=plane[node];
      positions.push(x0+i*dx,y0+j*dy,z0+level*dz);
      const value=sample?(field==='pressure'?sample[0]/.5:(sample[1]/volume.inletSpeed-1)/.35):0;
      color.copy(neutral).lerp(value<0?low:high,Math.min(1,Math.abs(value)));
      colors.push(color.r,color.g,color.b);
      if(i+1<nx&&j+1<ny){
        const upper=node+nx;
        if(plane[node]&&plane[node+1]&&plane[upper]&&plane[upper+1])
          indices.push(node,node+1,upper,upper,node+1,upper+1);
      }
    }
    geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
    geometry.setAttribute('color',new T.Float32BufferAttribute(colors,3));
    geometry.setIndex(indices);
    geometry.computeBoundingSphere();
  }
  return {mesh,update};
}
