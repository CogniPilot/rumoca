import T from './vendor/three-browser.mjs';

export function installTwistVanes(parent,el,changed){
  const rig=new T.Group();rig.rotation.x=-Math.PI/2;parent.add(rig);
  const material=new T.MeshStandardMaterial({color:0xbeb59e,side:T.DoubleSide,roughness:.78});
  const wireMaterial=new T.MeshStandardMaterial({color:0x818d95,metalness:.65,roughness:.35});
  const offsets=new Array(8).fill(0),controls=[],wires=[];
  const surfaces=new T.InstancedMesh(new T.PlaneGeometry(1,1,6,21),material,20);
  for(let j=0;j<20;j++)surfaces.setMatrixAt(j,new T.Matrix4().makeTranslation(0,(j-9.5)*.35,0));
  surfaces.frustumCulled=false;rig.add(surfaces);
  for(let i=0;i<8;i++){
    const wire=new T.Mesh(new T.CylinderGeometry(.005,.005,7,8),wireMaterial);
    wire.position.set(-3.65,.0,i*.5);rig.add(wire);wires.push(wire);
    const label=document.createElement('label'),range=document.createElement('input'),readout=document.createElement('output');
    label.append((i*.5).toFixed(1)+' m　',range,readout);range.type='range';range.min=-120;range.max=120;range.value=0;
    range.setAttribute('aria-label','Wire at '+(i*.5)+' metres');controls.push({range,readout});
    range.oninput=()=>{offsets[i]=Number(range.value)/1000;el('vanes').checked=true;update();changed();};
    el('wire-controls').append(label);
  }
  function update(){
    const pos=surfaces.geometry.attributes.position;
    for(let row=0;row<=21;row++)for(let col=0;col<=6;col++){
      const z=3.5*(1-row/21),lo=Math.min(6,Math.floor(z/.5)),dy=T.MathUtils.lerp(offsets[lo],offsets[lo+1],z/.5-lo),f=col/6;
      pos.setXYZ(row*7+col,-4.25+.6*f,dy*f*f,z);
    }
    pos.needsUpdate=true;surfaces.geometry.computeVertexNormals();
    controls.forEach(({range,readout},i)=>{range.value=offsets[i]*1000;readout.value=' '+Math.round(offsets[i]*1000)+' mm';wires[i].position.y=offsets[i];});
    rig.visible=el('vanes').checked;
  }
  el('wire-reset').onclick=()=>{offsets.fill(0);update();changed();};update();
  return {update,settings:()=>el('vanes').checked?offsets.slice():new Array(8).fill(0)};
}
