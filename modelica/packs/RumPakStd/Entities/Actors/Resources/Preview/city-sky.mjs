import {BackSide,Mesh,ShaderMaterial,SphereGeometry} from './vendor/three.module.mjs';

export function citySky(){
  const material=new ShaderMaterial({
    side:BackSide,
    depthWrite:false,
    vertexShader:`
      varying vec3 direction;
      void main(){
        direction=position;
        gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);
      }
    `,
    fragmentShader:`
      varying vec3 direction;
      float hash(vec2 p){return fract(sin(dot(p,vec2(127.1,311.7)))*43758.55);}
      float noise(vec2 p){
        vec2 i=floor(p),f=fract(p);
        f=f*f*(3.-2.*f);
        return mix(mix(hash(i),hash(i+vec2(1,0)),f.x),mix(hash(i+vec2(0,1)),hash(i+1.),f.x),f.y);
      }
      void main(){
        vec3 view=normalize(direction);
        float altitude=max(0.,view.y);
        vec3 sky=mix(vec3(.50,.68,.85),vec3(.09,.29,.61),pow(altitude,.44));
        vec2 p=view.xz/(.23+altitude)*2.7;
        float clouds=smoothstep(.57,.74,.62*noise(p)+.26*noise(2.3*p)+.12*noise(4.2*p));
        sky=mix(sky,vec3(.70,.79,.89),clouds*smoothstep(.06,.30,altitude)*.49);
        gl_FragColor=vec4(sky,1.);
        #include <colorspace_fragment>
      }
    `
  });
  const sky=new Mesh(new SphereGeometry(180,24,12),material);
  sky.renderOrder=-100;
  return sky;
}
