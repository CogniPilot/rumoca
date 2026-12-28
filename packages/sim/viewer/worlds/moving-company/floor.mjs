import * as T from '../../vendor/three.module.mjs';
import {presentationPass} from './resolve.mjs';
import {patterns, surface} from './surfaces.mjs';
import {areaLighting,floorShadows} from './penumbra.mjs';

const declarations = patterns + areaLighting + `
uniform bool blue;
uniform vec2 pitch;
uniform vec2 gridAnchor;
uniform sampler2D reflection;
uniform mat4 mirrorProjection;
uniform vec4 foundation[16];
uniform int rectangles;
uniform bool batchView;
uniform vec2 dropZone;
uniform float blur;
float lines(vec2 p, vec2 spacing, float width){
  vec2 d=abs(fract(p/spacing+.5)-.5)*spacing;
  vec2 filterWidth=max(vec2(.0001),fwidth(p));
  vec2 lines=clamp((width-d)/filterWidth+.5,0.,1.)*min(vec2(1.),2.*width/filterWidth);
  return max(lines.x,lines.y);
}
`;
const finish = `
  vec2 m = pointENU.xy;
  vec2 tile = m - vec2(.38,.0);
  float joint = blue ? 0. : grout(tile,.80);
  vec2 grid=m-gridAnchor;
  float boundary=lines(grid,pitch,.014);
  float gridInk=max(.59*boundary,.135*lines(grid,vec2(1.),.003));
  float cellFade = 1. - smoothstep(16.,65.,length(vViewPosition));
  float variation = .018*grain(floor(tile/.80));
  float noise = grain(floor(m*800.));
  float ao = occlusion(vec2(m.x,-m.y));
  float light = .958;
  if (!batchView) {
    float base = 100.;
    for(int i=0;i<rectangles;i++){
      vec4 solid = foundation[i];
      base=min(base,footprint(m-solid.xy,solid.zw));
    }
    ao += .23*exp(-31.*base)+.16*exp(-3.5*base);
    light=.935+.065*cos(dot(m,vec2(.9,.6))+.4);
  }
  vec3 color = outgoingLight * (light+noise*.011+variation);
  if(blue)color=mix(color,vec3(.94,.966,.98)*light,gridInk);
  vec4 q = mirrorProjection*vec4(m.x,0.,-m.y,1.);
  vec2 mirrorUV = .5*(q.xy/q.w+1.);
  float angle = 1. - abs(normalize(vViewPosition).z);
  float gloss = (.20+.035*angle-.15*joint)*(blue?(.35+.62*cellFade):1.);
  vec3 reflected = textureLod(reflection, mirrorUV,blur+noise*.14).rgb;
  color = mix(color,reflected,gloss);
  color *= 1. - .31*joint;
  vec2 d = abs(m-dropZone);
  float corners = seam(max(d.x,d.y)-.365,.013) *
    smoothstep(.18,.19,min(d.x,d.y));
  color = mix(color,vec3(.95,.36,.07),batchView ? 0. : corners*.95);
  outgoingLight = color*max(.075,1.-ao);
`;

function bounds(row) {
  return new T.Vector4(row[0],row[1],row[3],row[4]);
}

export function tileFloor(scene, renderer, data, sun, stock, pitch) {
  const fleet=!!pitch;
  const blue=stock.blue;
  const shadows=floorShadows(scene,renderer,sun,fleet);
  const present=presentationPass(renderer);
  const mirror = new T.PerspectiveCamera();
  mirror.layers.set(1);
  const buffer = new T.WebGLRenderTarget(2,2,{
    minFilter:T.LinearMipmapLinearFilter, generateMipmaps:true,
  });
  const matrix = new T.Matrix4();
  const blur = {value:2};
  const uniforms = {
    ...shadows.uniforms,blue:{value:blue},pitch:{value:new T.Vector2(...(pitch??[11,10]))},
    gridAnchor:{value:fleet ? new T.Vector2() : new T.Vector2(-4,-5)},
    reflection:{value:buffer.texture}, mirrorProjection:{value:matrix}, blur,
    batchView:{value:fleet}, rectangles:{value:data.solids.length},
    foundation:{value:Array.from({length:16},(_,i)=>bounds(data.solids[i]??data.landing))},
    dropZone:{value:new T.Vector2(...data.destination)},
  };
  const size=fleet?5000:160;
  const base=blue?stock.epoxy:stock.enamel;
  const material = surface({color:blue?0xe2e8ec:0xfaffff, roughness:.43, envMapIntensity:.40,
    map:base,bumpMap:base,bumpScale:.0004},uniforms,declarations,finish);
  const floor = new T.Mesh(new T.PlaneGeometry(size,size),material);
  const uv=floor.geometry.attributes.uv;
  for(let i=0;i<uv.count;i++)uv.setXY(i,(uv.getX(i)-.5)*size/1.9,(uv.getY(i)-.5)*size/1.9);
  floor.rotation.x = -Math.PI/2;
  floor.receiveShadow = true;
  scene.add(floor);

  const aim = new T.Vector3();
  return camera => {
    const w = Math.min(fleet?860:1100, Math.ceil(renderer.domElement.width*(fleet ? .48 : .68)));
    const h = Math.max(1,Math.round(w/camera.aspect));
    buffer.setSize(w,h);
    blur.value = Math.max(1.3, Math.log2(h/115));
    mirror.projectionMatrix.copy(camera.projectionMatrix);
    mirror.position.copy(camera.position);
    mirror.position.y *= -1;
    camera.getWorldDirection(aim);
    aim.y *= -1;
    mirror.up.set(0,-1,0);
    mirror.lookAt(aim.add(mirror.position));
    mirror.updateMatrixWorld();
    matrix.multiplyMatrices(mirror.projectionMatrix,mirror.matrixWorldInverse);
    floor.visible = false;
    renderer.setRenderTarget(buffer);
    renderer.render(scene,mirror);
    renderer.setRenderTarget(null);
    floor.receiveShadow = !shadows.update();
    floor.visible = true;
    present(scene,camera);
  };
}
