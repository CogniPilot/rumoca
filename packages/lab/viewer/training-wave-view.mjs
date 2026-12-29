import {forEachGridEdge,surfaceGridColor} from './physics-geometry.mjs';
import {TrainingWaveVertexStage,TrainingWaveFragmentStage,TrainingGridVertexStage,
  TrainingGridFragmentStage,packSwellVector} from './generated/earth-materials.mjs';

// Draw the surface and its grid from the same Modelica swell samples.
export function trainingWaveView(T,scene,capacity,halfWidth){
  const divisions=12,side=divisions+1,positions=[],strength=[];
  forEachGridEdge(side,side,(i,j,line)=>{
    const major=Number(line%3===0);
    for(const node of [i,j]){
      positions.push(2*(node%side)/divisions-1,2*Math.floor(node/side)/divisions-1,0);
      strength.push(major);
    }
  });
  const centers=new Float32Array(2*capacity),swells=new Float32Array(4*capacity);
  const center=new T.InstancedBufferAttribute(centers,2).setUsage(T.DynamicDrawUsage);
  const swell=new T.InstancedBufferAttribute(swells,4).setUsage(T.DynamicDrawUsage);
  const patchRadius={value:halfWidth};
  function geometry(position,index){
    const shape=new T.InstancedBufferGeometry();
    shape.setAttribute('position',position);
    if(index)shape.setIndex(index);
    shape.setAttribute('waveCenter',center);shape.setAttribute('waveSwell',swell);shape.instanceCount=0;
    return shape;
  }
  const plane=new T.PlaneGeometry(2,2,divisions,divisions);
  const surface=new T.Mesh(geometry(plane.attributes.position,plane.index),new T.ShaderMaterial({
    transparent:true,depthWrite:false,side:T.DoubleSide,uniforms:{patchRadius},
    vertexShader:TrainingWaveVertexStage,fragmentShader:TrainingWaveFragmentStage
  }));
  const lattice=geometry(new T.Float32BufferAttribute(positions,3));
  lattice.setAttribute('majorLine',new T.Float32BufferAttribute(strength,1));
  const grid=new T.LineSegments(lattice,new T.ShaderMaterial({
    transparent:true,depthWrite:false,uniforms:{patchRadius,color:{value:new T.Color(surfaceGridColor)}},
    vertexShader:TrainingGridVertexStage,fragmentShader:TrainingGridFragmentStage
  }));
  surface.name='Local swell surface';grid.name='Local swell grids';grid.renderOrder=1;
  for(const mesh of [surface,grid])mesh.frustumCulled=false;
  scene.add(surface,grid);
  return {set(i,x,y,amplitude,k,bearing,phase){
    centers[2*i]=x;centers[2*i+1]=y;
    swells[4*i]=amplitude;packSwellVector(k,bearing,swells,4*i+1);swells[4*i+3]=phase;
  },flush(count,focused){
    patchRadius.value=focused?12:halfWidth;
    surface.geometry.instanceCount=grid.geometry.instanceCount=count;
    center.needsUpdate=swell.needsUpdate=true;
  },dispose(){
    for(const mesh of [surface,grid]){mesh.removeFromParent();mesh.geometry.dispose();mesh.material.dispose();}
  }};
}
