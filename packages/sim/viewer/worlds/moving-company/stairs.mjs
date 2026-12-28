import * as T from '../../vendor/three.module.mjs';
import {coat,finishSpec} from './finishes.mjs';
import {rounded, surface, patterns} from './surfaces.mjs';

const declarations = patterns + `
uniform vec4 tread;
uniform vec4 parcel;
uniform float riser, isLanding, isTop;
uniform vec2 direction;
uniform float contactShade;
`;
const finish = `
  vec3 p = vec3(dot(direction,pointENU.xy),dot(vec2(-direction.y,direction.x),pointENU.xy),pointENU.z);
  float edge = p.x - tread.x;
  float back = tread.y - p.x;
  float down = tread.z - p.z;
  float side = tread.w - abs(p.y);
  float topFace = 1. - smoothstep(.0,.009,down);
  float frontFace = 1. - smoothstep(.0,.009,edge);
  float skirt = 1. - smoothstep(.0,.009,side);
  float crease = (1.-isLanding)*exp(-abs(back)*27.)*topFace;
  float base = pow(max(0.,1.-abs(riser-down)/riser),4.)*frontFace;
  float joint = seam(down-.032,.0016);
  float detail = .018*grain(floor(p.xy*700.) + p.z);
  float shade = (1. - .165*crease - .16*base);
  shade *= 1. - .28*exp(-p.z*22.) - .11*exp(-p.z*2.8);
  shade *= 1. - .20*joint;
  shade *= 1. - .14*skirt*exp(-abs(back)*7.)*(1.-isLanding);
  float trim = seam(edge-.034,.006)*topFace*(1.-isLanding);
  float seamTop = grout(p.xy, .80) * isLanding * topFace;
  float gap = footprint(pointENU.xy-parcel.xy,parcel.zw);
  shade *= 1. - (.62*exp(-gap*48.) + .18*exp(-gap*7.))*topFace*isTop*contactShade;
  shade *= 1. - .24*seamTop - .22*trim;
  outgoingLight *= shade + detail;
`;

export function stairs(scene, layout, stock) {
  const [x,y] = layout.pickup, [w,d] = layout.cartonSize;
  const parcel = Math.abs(Math.sin(layout.yaw))>.5 ?
    new T.Vector4(x,y,d*.5,w*.5) : new T.Vector4(x,y,w*.5,d*.5);
  const contactShade={value:1};
  for (const [i,row] of layout.solids.entries()) {
    const [a,b,c,dx,dy,dz] = row;
    const {dx:u,dy:v,isPad}=layout.path[i];
    const s=a*u+b*v, half=u?dx:dy;
    const uniforms = {
      contactShade, tread:{value:new T.Vector4(s-half,s+half,c+dz,u?dy:dx)}, parcel:{value:parcel},
      riser:{value:layout.rise},direction:{value:new T.Vector2(u,v)},
      isLanding:{value:Number(isPad)},isTop:{value:Number(row===layout.landing)},
    };
    const material = surface({color:0xf6f6f5,roughness:.56,envMapIntensity:.43},
      uniforms,declarations,finish);
    coat(material,stock,finishSpec(stock,layout,i));
    const step = rounded(dx*2,dz*2,dy*2,.006,material);
    step.position.set(a,c,-b);
    step.layers.enable(1);
    scene.add(step);
  }
  return contactShade;
}
