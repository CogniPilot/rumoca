// A continuous breaking sheet between the leading wet chine and the surface.
// The lip follows a ballistic arc, spreading outward as it runs aft. The
// outer edge rides on the actual wave and dissolves into the stern wash.
export function bowSheet(T,group,surface,slender=false,light){
  const n=slender?80:144,m=24,stride=(n+1)*(m+1),size=2*stride;
  const geometry=new T.BufferGeometry(),indices=[];
  const xyz=new T.BufferAttribute(new Float32Array(3*size),3).setUsage(T.DynamicDrawUsage);
  const uv=new T.BufferAttribute(new Float32Array(2*size),2);
  for(let side=0;side<2;side++)for(let i=0;i<=n;i++)for(let j=0;j<=m;j++){
    const a=side*stride+i*(m+1)+j,b=a+m+1;
    uv.setXY(a,i/n,j/m);
    if(i<n&&j<m)indices.push(a,a+1,b,b,a+1,b+1);
  }
  geometry.setIndex(indices);geometry.setAttribute('position',xyz);geometry.setAttribute('uv',uv);
  const power={value:new T.Vector2()},phase={value:new T.Vector2()};
  const sideIndex=new Float32Array(size);sideIndex.fill(1,stride);
  geometry.setAttribute('bank',new T.BufferAttribute(sideIndex,1));
  const material=new T.ShaderMaterial({
    uniforms:{power,phase,...light},transparent:true,depthWrite:false,side:T.DoubleSide,forceSinglePass:true,
    vertexShader:`
      attribute float bank;varying vec2 st;varying float strength,drift;varying vec3 world;
      uniform vec2 power,phase;
      void main(){
        st=uv;strength=mix(power.x,power.y,bank);drift=mix(phase.x,phase.y,bank);
        world=(modelMatrix*vec4(position,1.)).xyz;
        gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);
      }`,
    fragmentShader:`
      varying vec2 st;varying float strength,drift;varying vec3 world;
      uniform vec3 sunDir;uniform float storm;
      float hash(vec2 p){
        vec3 h=fract(p.xyx*vec3(.1031,.103,.0973));
        h+=dot(h,h.yzx+33.33);
        return fract((h.x+h.y)*h.z);
      }
      float noise(vec2 q){
        vec2 k=floor(q),f=fract(q);f=f*f*(3.-2.*f);
        return mix(mix(hash(k),hash(k+vec2(1,0)),f.x),mix(hash(k+vec2(0,1)),hash(k+1.),f.x),f.y);
      }
      void main(){
        vec2 q=vec2(12.*st.x-drift,4.*st.y);
        float curl=noise(q+noise(q*.7));
        float foam=.42*curl+.32*noise(3.7*q+curl)+.26*noise(q*15.);
        float u=st.x+.18*(foam-.5);
        float fade=smoothstep(0.,.105,st.x)*(1.-smoothstep(.28,1.,u));
        float alpha;
        vec3 tint;
        ${slender?`
        // Stretch bubbles into streaks of aerated water along the chine.
        vec2 streak=vec2(7.*st.x-.58*drift,13.*st.y+1.35*curl);
        float lace=.55*noise(streak)+.29*noise(streak*3.8)+.16*noise(q*22.);
        float v=st.y+.58*(foam-.5);
        tint=mix(vec3(.42,.58,.6),vec3(1.03,.99,.91),clamp(foam+.41-.44*v,0.,1.));
        float roll=st.y+.30*(curl-.5)+.20*(lace-.5);
        float face=1.-smoothstep(.29,.92,roll);
        float cap=smoothstep(.06,.26,roll)*(1.-smoothstep(.38,.83,roll));
        float broken=smoothstep(.30,.67,.6*foam+.4*lace+.22*strength);
        float bubbles=smoothstep(.29,.72,.53*lace+.47*noise(streak*vec2(6.,4.)+q));
        float fringe=cap*broken*(.64+.36*bubbles);
        vec3 glass=mix(vec3(.015,.14,.18),vec3(.35,.57,.65),face);
        tint=mix(glass,tint,clamp(1.12*fringe+foam*sqrt(strength)*.73,0.,1.));
        float contact=smoothstep(.0,.14,st.y)*(1.-smoothstep(.57,.98,roll));
        alpha=fade*contact*sqrt(strength)*(.48+.4*fringe+.28*bubbles);
        // Tear holes in the thin leading lip as the bow dives through chop.
        alpha*=1.-smoothstep(.39,.86,st.y)*(.94-.86*bubbles);
        `:`
        float crest=st.y+.38*(foam-.5)+.21*(curl-.5);
        float broken=smoothstep(.29,.67,foam+.10*strength);
        fade*=1.-.3*smoothstep(.55,.92,st.y);
        float lip=smoothstep(.16,.38,crest)*(1.-smoothstep(.48,.74,crest));
        float sheet=smoothstep(.0,.09,st.y)*(1.-smoothstep(.41,.92,crest));
        sheet*=1.-smoothstep(.37,.87,st.y+.24*(foam-.5));
        sheet*=mix(.24,1.,smoothstep(.22,.58,foam+.23*lip));
        alpha=fade*sqrt(strength)*sheet*(.44+.46*broken+.28*lip);
        tint=mix(vec3(.12,.32,.37),vec3(1.18,1.23,1.25),min(1.,broken+.48*lip));
        `}
        vec3 normal=normalize(cross(dFdx(world),dFdy(world)));
        vec3 ray=normalize(world-cameraPosition);
        float day=smoothstep(-.12,.22,sunDir.z);
        float back=pow(max(0.,dot(sunDir,ray)),4.);
        float light=.74+.31*max(0.,dot(normal,sunDir))+.43*back;
        tint*=mix(vec3(.055,.09,.14),mix(vec3(.91,.61,.41),vec3(1.,.99,.96),smoothstep(0.,.36,sunDir.z))*light,day*(1.-.56*storm));
        if(alpha<.01)discard;
        gl_FragColor=vec4(tint,min(.94,alpha));
        #include <tonemapping_fragment>
        #include <colorspace_fragment>
      }`
  });
  const mesh=new T.Mesh(geometry,material);
  mesh.name='Breaking bow sheet';mesh.frustumCulled=false;group.add(mesh);
  // Modelica publishes 25 stations per shoulder. Interpolate the last
  // samples in hull coordinates before tessellating the folded surface.
  const profiles=[new Float32Array(100),new Float32Array(100)];
  // The fold needs many more vertices than the water beneath it. Sample
  // across the actual span, including both feet, then interpolate by offset.
  const levels=new Float64Array(m+1);
  const shape=Array.from({length:m+1},(_,j)=>{
    const v=j/m,face=Math.sin(Math.PI*v);
    return {v,face,curl:Math.exp(-((v-.47)**2)/.014),height:Math.pow(face,.82)};
  });
  function update(side,x,y,c,s,speed,stations,p,dt,reach=0,lead=0,inset=0,hull=0){
    const start=100*(2*hull+side),profile=profiles[side];
    if(!stations||!(stations[start+96]>0))return;
    const blend=profile[96]&&dt>0?1-Math.exp(-dt/.09):1;
    for(let i=0;i<100;i++)profile[i]+=blend*(stations[start+i]-profile[i]);
    const sign=1-2*side,energy=Math.min(1,p*1.6);
    power.value.setComponent(side,energy);
    const distance=profile[96]-profile[0];
    // Texture advection affects flecks of foam only.
    phase.value.setComponent(side,phase.value.getComponent(side)+dt*speed*(slender?4:8)/distance);
    for(let i=0;i<=n;i++){
      const u=i/n,root=slender?0:1-T.MathUtils.smoothstep(u,0,.18);
      const k=Math.min(23,Math.floor(24*u)),f=24*u-k;
      const sample=j=>profile[4*k+j]*(1-f)+profile[4*k+j+4]*f;
      const aft=sample(0),shoulder=sample(2),breaking=energy*sample(3);
      const trail=aft-(Math.min(aft,.105*distance)+lead)*root;
      const across=sign*(reach+sample(1)*(slender?.72+.28*energy:energy));
      const originX=x-c*trail+s*sign*inset*root,originY=y-s*trail-c*sign*inset*root;
      const width=slender?1:1.43,start=slender?0:-.20;
      const steps=slender?1:Math.min(m,Math.max(1,Math.ceil(Math.abs(across)*width/.14)));
      for(let j=0;j<=steps;j++){
        const off=across*(start+width*j/steps);
        levels[j]=surface(originX-s*off,originY+c*off,true);
      }
      const lift=Math.sqrt(energy)*shoulder;
      for(let j=0;j<=m;j++){
        // The lip runs ahead of the water below it. Fold only the face
        // near the crest, leaving both feet on the sampled waterline.
        const {v,face}=shape[j];
        const curl=breaking*shape[j].curl;
        const span=v+.18*curl*face;
        const f=span*1.43-(slender?.31:.20),off=across*f;
        const height=lift*shape[j].height*(1+.34*curl);
        const index=steps*Math.max(0,Math.min(1,slender?f:span)),lo=Math.min(steps-1,Math.floor(index));
        const level=levels[lo]+(levels[lo+1]-levels[lo])*(index-lo);
        xyz.setXYZ(side*stride+i*(m+1)+j,originX-s*off,originY+c*off,level+height-.008);
      }
    }
    xyz.needsUpdate=true;
    mesh.visible=true;
  }
  return {update,hide(){mesh.visible=false;power.value.set(0,0);},dispose(){geometry.dispose();material.dispose();mesh.removeFromParent();}};
}
