function makeRotor(T,sub,id,center,axis,material,hubMaterial){
 const pod=new T.Group();pod.position.fromArray(center);
 pod.quaternion.setFromUnitVectors(new T.Vector3(0,0,1),new T.Vector3(...axis));
 sub.add(pod);
 const rotor=new T.Group();pod.add(rotor);
 const hub=new T.Mesh(new T.SphereGeometry(.0125,14,10),hubMaterial);hub.scale.z=1.6;rotor.add(hub);
 const handed=id%2===0?1:-1;
 const profile=new T.Shape();profile.moveTo(.006,-.003);profile.quadraticCurveTo(.024,-.0095,.0425,.004);
 profile.quadraticCurveTo(.0415,.0115,.0315,.012);profile.quadraticCurveTo(.0275,.006,.009,.0045);profile.closePath();
 const blade=new T.ExtrudeGeometry(profile,{depth:.0015,bevelEnabled:false,curveSegments:6});
 for(let i=0;i<3;i++){
   const m=new T.Mesh(blade,material);m.rotation.z=i*2*Math.PI/3;m.rotation.x=.14*handed;rotor.add(m);
 }
 return {center:new T.Vector3(...center),axis:new T.Vector3(...axis),rotor,handed};
}
function bubbleWake(T,scene,sub,includeInWater,lighting){
 const {limit,propellerSpin,bubbleJet,bubbleOutlet,bubbleWet,bubbleSeed,bubbleStep}=lighting.bubbles;
 const xyz=new Float32Array(limit*3),strength=new Float32Array(limit),life=new Float32Array(limit),velocity=new Float32Array(limit*3);
 const geometry=new T.BufferGeometry(),pos=new T.BufferAttribute(xyz,3),alpha=new T.BufferAttribute(strength,1);
 geometry.setAttribute('position',pos);geometry.setAttribute('strength',alpha);
 const material=new T.ShaderMaterial({transparent:true,depthWrite:false,
   uniforms:{pixels:{value:500},viewportHeight:{value:500},...lighting.uniforms},
   vertexShader:lighting.bubbleVertex,fragmentShader:lighting.bubbleFragment});
 const points=new T.Points(geometry,material);points.name='Propeller bubbles';points.frustumCulled=false;includeInWater(points);scene.add(points);
 const viewport=new T.Vector4();
 points.onBeforeRender=renderer=>{
   const height=renderer.getCurrentViewport(viewport).w;
   material.uniforms.pixels.value=height;
   material.uniforms.viewportHeight.value=renderer.domElement.clientHeight;
 };
 const outlet=new T.Vector3(),origin=new T.Vector3(),jet=new T.Vector3();
 const rotors=sub.userData.rotors,fractions=new Float64Array(rotors.length);
 const spin={},plume={},birth={},point={};
 let head=0;
 return (dt,rpm,cavitation,current,height,surfaceAt)=>{
   for(let i=0,j=0;i<limit;i++,j+=3){
     if(!strength[i])continue;
     bubbleStep(point,life[i],dt,xyz[j],xyz[j+1],xyz[j+2],velocity[j],velocity[j+1],velocity[j+2]);
     life[i]=point.remaining;strength[i]=point.strength;
     xyz[j]=point.x;xyz[j+1]=point.y;xyz[j+2]=point.z;
   }
   for(let i=0;i<rotors.length;i++){
     const {center,axis,rotor,handed}=rotors[i];
     origin.copy(center).applyQuaternion(sub.quaternion).add(sub.position);
     propellerSpin(spin,rotor.rotation.z,handed,rpm[i],dt,origin.z);
     rotor.rotation.z=spin.phase;
     if(!spin.active)continue;
     jet.copy(axis).applyQuaternion(sub.quaternion).multiplyScalar(spin.direction);
     const surface=spin.probe?surfaceAt?.(origin.x,origin.y,true):undefined;
     const known=Number(surface!==undefined);
     bubbleJet(plume,rpm[i],dt,cavitation[i],origin.z,jet.z,known,surface??0,fractions[i]);
     fractions[i]=plume.remainder;
     for(let n=0;n<plume.emissions;n++){
       bubbleOutlet(outlet,spin.direction,Math.random(),Math.random())
         .applyQuaternion(rotor.parent.quaternion).applyQuaternion(sub.quaternion).add(origin);
       if(!bubbleWet(known,surface??0,outlet.z))continue;
       bubbleSeed(birth,head,limit,Math.random(),jet.x,jet.y,jet.z,plume.speed,
         current[0],current[1],current[2],Math.random(),Math.random(),Math.random());
       life[head]=birth.remaining;strength[head]=birth.strength;
       const j=3*head;
       outlet.toArray(xyz,j);
       velocity[j]=birth.vx;velocity[j+1]=birth.vy;velocity[j+2]=birth.vz;
       head=birth.nextSlot;
     }
   }
   pos.needsUpdate=true;alpha.needsUpdate=true;
 };
}
