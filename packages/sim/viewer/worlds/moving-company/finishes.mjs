// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';

// A course keeps its finish when switching between individual and batch
// views. The top and underframe share one draw, even for a mixed batch.
export function finishSpec(stock,data,index) {
  const {dx,dy,isPad}=data.path[index];
  const pattern=data.finish;
  const kind=!stock.blue?0:([1,2,3,4,2,1,4,3][pattern]);
  const deck=stock.blue && isPad && (pattern===4||pattern===5) ? 3-kind : kind;
  return [deck,dx,dy,data.solids[index][5]];
}

const fields=`
varying vec3 stockPoint;
flat varying vec3 deck;
`;
const vertex=`
  vec4 local=vec4(transformed,1.);
  #ifdef USE_INSTANCING
    local=instanceMatrix*local;
  #endif
  stockPoint=(modelMatrix*local).xyz;
  deck=finishRow.xyz;
  stockPoint.y=finishRow.w*2.-stockPoint.y;
`;
const paint=`
  vec2 along=deck.yz;
  vec2 pos=vec2(stockPoint.x,-stockPoint.z);
  vec2 grainUV=vec2(dot(pos,vec2(-along.y,along.x)),dot(pos,along));
  float below=stockPoint.y;
  float cover=1.-smoothstep(.023,.0245,below);
  vec2 uvPanel=vec2(pos.x+pos.y,below);
  float wood=step(1.5,deck.x)*(1.-step(2.5,deck.x));
  float rail=step(3.5,deck.x);
  vec3 bark=texture2D(mapleGrain,grainUV/1.15).rgb;
  vec3 treadRubber=texture2D(stairMat,grainUV*.94).rgb;
  vec3 coated=texture2D(coatEnamel,mix(uvPanel,grainUV,cover)).rgb;
  vec3 stain=mix(vec3(1.),vec3(.52,.73,.96),step(2.5,deck.x));
  vec3 skin=mix(treadRubber*stain,bark,wood);
  if(deck.x==3.)skin=coated*vec3(.52,.60,.65);
  vec3 frame=coated*mix(vec3(.97,1.,1.02),vec3(.30,.37,.44),rail);
  vec3 sampleColor=deck.x<.5?coated*1.36:mix(frame,skin,cover);
  diffuseColor.rgb*=sampleColor;
  float fiber=dot(sampleColor,vec3(.26,.65,.09));
  float relief=mix(.00021,.00125,cover*(1.-wood))*fiber;
  float gloss=mix(.49,mix(.84,.48,wood),cover)-.085*fiber;
`;

export function coat(material,stock,row) {
  const compile=material.onBeforeCompile;
  const key=material.customProgramCacheKey();
  const attribute=row?'uniform':'attribute';
  material.customProgramCacheKey=()=>key+attribute+paint;
  material.onBeforeCompile=shader=>{
    compile(shader);
    shader.uniforms.mapleGrain={value:stock.timber??stock.enamel};
    shader.uniforms.stairMat={value:stock.rubber??stock.enamel};
    shader.uniforms.coatEnamel={value:stock.enamel};
    if(row)shader.uniforms.finishRow={value:new T.Vector4(...row)};
    shader.vertexShader=fields+attribute+' vec4 finishRow;\n'+shader.vertexShader
      .replace('#include <begin_vertex>','#include <begin_vertex>\n'+vertex);
    shader.fragmentShader=fields+'uniform sampler2D mapleGrain,stairMat,coatEnamel;\n'+shader.fragmentShader
      .replace('#include <map_fragment>',paint)
      .replace('#include <roughnessmap_fragment>','float roughnessFactor=gloss;')
      .replace('#include <normal_fragment_maps>',`
        vec3 dpdx=dFdx(-vViewPosition),dpdy=dFdy(-vViewPosition);
        vec3 x=cross(dpdy,normal),y=cross(normal,dpdx);
        float det=dot(dpdx,x);
        vec3 slope=(dFdx(relief)*x+dFdy(relief)*y)*sign(det)/max(abs(det),1e-10);
        normal=normalize(normal-slope/max(1.,length(slope)*6.));
      `);
  };
  return material;
}

// Project the coating in rest coordinates. A moving link carries the finish
// with it and the same authored vertex colors survive all detail levels.
export function robotFinish(material,enamel) {
  const compile=material.onBeforeCompile;
  const key=material.customProgramCacheKey();
  material.customProgramCacheKey=()=>key+'-shell-coating';
  material.onBeforeCompile=shader=>{
    compile(shader);
    shader.uniforms.enamel={value:enamel};
    const fields='varying vec3 panelPoint, panelAxis;\n';
    shader.vertexShader=fields+shader.vertexShader.replace('#include <begin_vertex>',`
      #include <begin_vertex>
      panelPoint=position/.4;
      panelAxis=normal;`);
    shader.fragmentShader=fields+'uniform sampler2D enamel;\n'+shader.fragmentShader
      .replace('#include <map_fragment>',`
        vec3 blend=pow(abs(panelAxis),vec3(4.));
        blend/=max(dot(blend,vec3(1.)),.001);
        vec3 detail=blend.x*texture2D(enamel,panelPoint.zy).rgb+
                    blend.y*texture2D(enamel,panelPoint.xz).rgb+
                    blend.z*texture2D(enamel,panelPoint.xy).rgb;
        float tooth=dot(detail,vec3(.25,.65,.1))-.62;
        diffuseColor.rgb*=1.+.18*tooth;`)
      .replace('#include <roughnessmap_fragment>',`
        #include <roughnessmap_fragment>
        roughnessFactor=clamp(roughnessFactor+.35*tooth,.2,.6);`);
  };
}
