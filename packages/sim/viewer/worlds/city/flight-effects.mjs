import * as T from '../../vendor/three.module.mjs';

const fragment = `
#include <common>
uniform vec3 eye;
uniform float strength, time, kind, floorY, waterImpact;
varying vec3 local;
#include <logdepthbuf_pars_fragment>

float hash(vec3 p) {
  p = fract(p * .3183099 + .1);
  p *= 17.0;
  return fract(p.x * p.y * p.z * (p.x+p.y+p.z));
}
float noise(vec3 p) {
  vec3 i=floor(p), f=fract(p); f=f*f*(3.-2.*f);
  return mix(mix(mix(hash(i),hash(i+vec3(1,0,0)),f.x),
                 mix(hash(i+vec3(0,1,0)),hash(i+vec3(1,1,0)),f.x),f.y),
             mix(mix(hash(i+vec3(0,0,1)),hash(i+vec3(1,0,1)),f.x),
                 mix(hash(i+vec3(0,1,1)),hash(i+vec3(1,1,1)),f.x),f.y),f.z);
}
vec4 flow(vec3 p) {
  float down=.5-p.x;
  float spread=length(p.yz);
  float turbulence=noise(p*vec3(13.,7.,7.)-vec3(time*9.,0.,0.));
  if (kind < .5) {
    float diamonds=.5+.5*cos(down*43.+.6*turbulence);
    float width=(.30+.045*turbulence-.10*diamonds)*(1.-.57*down);
    float density=exp(-3.4*spread*spread/(width*width))*(1.-smoothstep(.16,1.,down));
    vec3 heat=mix(vec3(4.9,3.1,1.72),vec3(1.3,.39,.28),smoothstep(.02,.94,down));
    return vec4(heat*(.64+.83*pow(diamonds,4.)),density*strength);
  }
  if (kind < 1.5) {
    float radius=.07+.50*down;
    float shell=exp(-pow((spread-radius)/(.10+.04*turbulence),2.));
    float density=shell*(.33+.67*turbulence)*smoothstep(0.,.12,down)*(1.-smoothstep(.56,1.,down));
    return vec4(vec3(.74,.81,.86),density*strength);
  }
  if (kind > 2.5) {
    vec2 wake = p.yz + vec2(.11*down,0.);
    float veil=exp(-pow(wake.x/(.06+.08*down),2.)-pow(wake.y/(.31-.12*down),2.));
    return vec4(vec3(.78,.85,.9),veil*(.45+.55*turbulence)*strength*(1.-smoothstep(.2,1.,down)));
  }
  vec3 q=p*vec3(1.,1.18,1.);
  float billow=noise(q*7.-vec3(0.,time*1.9,0.));
  float curl=noise(q*21.+billow*2.-vec3(0.,time*4.,0.));
  float radius=length(q)+.22*(.54-billow)+.09*(.5-curl);
  float opacity=(1.-smoothstep(.23,.43,radius))*(.5+curl);
  opacity*=smoothstep(0.,.038,p.y-floorY)*(1.-smoothstep(.41,.49,length(p)));
  float heat=1.-smoothstep(.08,.56,radius+.29*time+.12*(.5-curl));
  vec3 smoke=mix(vec3(.014,.012,.011),vec3(.16,.14,.12),billow*(.7+q.y));
  vec3 fire=mix(vec3(1.4,.072,.005),vec3(8.,3.7,.72),heat*heat);
  if(waterImpact>.5)return vec4(mix(vec3(.28,.46,.55),vec3(.93,.98,1.),opacity),opacity*strength);
  return vec4(mix(smoke,fire,heat),opacity*strength);
}
void main() {
  vec3 ray=normalize(local-eye);
  vec3 inv=1./(ray+1e-8);
  vec3 lo=(-.5-eye)*inv, hi=(.5-eye)*inv;
  vec3 enter=min(lo,hi), exit=max(lo,hi);
  float near=max(0.,max(enter.x,max(enter.y,enter.z)));
  float far=min(exit.x,min(exit.y,exit.z));
  // Intersect the fireball in local space and stop at the terrain.
  if(kind>1.5 && kind<2.5) {
    float mid=-dot(eye,ray);
    vec3 closest=eye+ray*mid;
    float span=sqrt(max(0.,.25-dot(closest,closest)));
    near=max(0.,mid-span);
    far=mid+span;
    if(ray.y<0.)far=min(far,(floorY-eye.y)/ray.y);
  }
  if (far<=near) discard;
  #include <logdepthbuf_fragment>
  vec3 color=vec3(0);
  float opacity=0., width=(far-near)/18.;
  for (int i=0;i<18;i++) {
    vec4 sampleValue=flow(eye+ray*(near+(float(i)+.5)*width));
    float weight=(1.-opacity)*(1.-exp(-sampleValue.a*width*12.));
    color+=weight*sampleValue.rgb;
    opacity+=weight;
    if (opacity>.995) break;
  }
  gl_FragColor=vec4(color/max(.001,opacity),opacity);
  #include <tonemapping_fragment>
  #include <colorspace_fragment>
}`;

function volume(parent, kind) {
  const uniforms = {
    waterImpact:{value:0}, floorY: {value:-1}, kind: {value: kind}, strength: {value: 0}, time: {value: 0}, eye: {value: new T.Vector3()},
  };
  // Testing the back of a box against the ground cuts a rectangular hole
  // through all the fire in front of it. Use the sphere's entry depth.
  const geometry = kind === 2 ? new T.SphereGeometry(.5,32,24) : new T.BoxGeometry(1,1,1);
  const mesh = new T.Mesh(geometry, new T.ShaderMaterial({
    uniforms, side: kind === 2 ? T.FrontSide : T.BackSide, transparent: true, depthWrite: false, fragmentShader: fragment,
    vertexShader: `
      #include <common>
      varying vec3 local;
      #include <logdepthbuf_pars_vertex>
      void main() {
        local=position;
        gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);
        #include <logdepthbuf_vertex>
      }`,
  }));
  mesh.visible = false;
  parent.add(mesh);
  return {
    mesh,
    draw(camera, strength, time) {
      mesh.visible = strength > 0.001;
      if (!mesh.visible) return;
      mesh.updateWorldMatrix(true, false);
      mesh.worldToLocal(uniforms.eye.value.copy(camera.position));
      uniforms.time.value = time;
      uniforms.strength.value = strength;
    },
    dispose() {
      mesh.removeFromParent();
      mesh.geometry.dispose();
      mesh.material.dispose();
    },
  };
}

export function mountFlightEffects(scene, airframe, signal) {
  const exhaust = volume(airframe, 0), vapor = volume(airframe, 1), impact = volume(scene, 2);
  const wingVapor = [-1.8,1.8].map(z => {
    const trail = volume(airframe,3);
    trail.mesh.position.set(-3.3,.35,z);
    trail.mesh.scale.set(9,1.6,3.9);
    return trail;
  });
  const petals = [];
  airframe.traverse(mesh => {
    const index = mesh.morphTargetDictionary?.NozzleOpen;
    if (index !== undefined) petals.push([mesh.morphTargetInfluences, index]);
  });
  const chamber = airframe.getObjectByName('Nozzle_interior');
  const hotMetal = chamber?.isMesh && chamber.material.clone();
  if (hotMetal) {
    chamber.material = hotMetal;
    hotMetal.emissive.setHex(0xff7b36);
  }
  vapor.mesh.position.x = -1.7;
  vapor.mesh.scale.set(10, 10, 13);
  const aircraftPosition = new T.Vector3();
  const source = new T.Vector3();
  signal.addEventListener('abort', () => {
    exhaust.dispose();
    vapor.dispose();
    impact.dispose();
    for (const trail of wingVapor) trail.dispose();
    if (hotMetal) hotMetal.dispose();
  }, {once: true});
  return (camera, time, power, condensation, shockSlope, crashTime, burner, wingCondensation, opening, age, height, water) => {
    const afterburner = Number.isFinite(burner) ? burner : Math.max(0, 2 * power - 1);
    const length = .8 + 9.2 * afterburner;
    const aperture = crashTime >= 0 ? 0 : opening ?? afterburner;
    for (const [weights, index] of petals) weights[index] = aperture;
    const diameter = 1.65 + .56 * aperture;
    exhaust.mesh.scale.set(length, diameter, diameter);
    exhaust.mesh.position.set(-7.365 - length / 2, -0.11, 0);
    exhaust.draw(camera, crashTime >= 0 ? 0 : 2.6 * afterburner, time);
    if (hotMetal) hotMetal.emissiveIntensity = crashTime >= 0 ? 0 : .48*power + 4.3*afterburner;
    vapor.mesh.scale.set(10, 9 + Math.min(4, shockSlope), 12 + Math.min(4, shockSlope));
    const exterior = aircraftPosition.copy(airframe.position).distanceToSquared(camera.position) > 18;
    vapor.draw(camera, crashTime >= 0 || !exterior ? 0 : 1.6 * condensation, time);
    for (const trail of wingVapor) trail.draw(camera,crashTime>=0 || !exterior ? 0 : 1.2*wingCondensation,time);
    if (crashTime >= 0) {
      airframe.getWorldPosition(source);
      impact.mesh.material.uniforms.waterImpact.value=Number(!!water);
      const size = 5 + 21*(1-Math.exp(-age*4)) + 3*age;
      impact.mesh.scale.set(size, size*(water ? .48 : .8+.28*age), size);
      impact.mesh.position.copy(source);
      impact.mesh.position.y += water ? -height + Math.max(0,3*age*(2-age)) : 1.4 + 2.8*age;
      impact.mesh.position.x += age*1.6;
      impact.mesh.material.uniforms.floorY.value =
        (source.y-height-impact.mesh.position.y)/impact.mesh.scale.y;
    }
    impact.draw(camera,crashTime < 0 ? 0 : 2.7*Math.exp(-age*(water ? 1.55 : .48)),age);
  };
}
