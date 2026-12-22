import {coastGLSL} from './coastal-surf-shaders.mjs';

export function coastalGround(material,layout) {
  material.onBeforeCompile = shader => {
    shader.uniforms.coastline={value:[layout.coastBase,layout.coastAmplitude,layout.coastWavelength,layout.beachSlope]};
    shader.uniforms.tide={value:layout.seaLevel};
    shader.vertexShader='varying vec3 groundPoint;\n'+shader.vertexShader.replace('#include <begin_vertex>',
      '#include <begin_vertex>\ngroundPoint=(modelMatrix*vec4(position,1.)).xyz;');
    shader.fragmentShader=coastGLSL+`
      varying vec3 groundPoint;
      float soilHash(vec2 p) {
        vec3 q=fract(p.xyx*.1031);
        q+=dot(q,q.yzx+33.33);
        return fract((q.x+q.y)*q.z);
      }
      float soilGrain(vec2 p) {
        vec2 q=floor(p),a=fract(p);
        a=a*a*(3.-2.*a);
        return mix(mix(soilHash(q),soilHash(q+vec2(1.,0.)),a.x),
          mix(soilHash(q+vec2(0.,1.)),soilHash(q+1.),a.x),a.y);
      }
    ` + shader.fragmentShader.replace('#include <color_fragment>',`
      #include <color_fragment>
      vec2 p=vec2(groundPoint.x,-groundPoint.z);
      float offshore=p.x-shoreWaterline(p.y);
      float wet=smoothstep(-7.,-1.,offshore+.65*soilGrain(p*.3));
      float sand=smoothstep(-39.,-22.,offshore);
      vec2 footprint=fwidth(p);
      float sampleSize=max(footprint.x,footprint.y);
      float coarse=.82+.29*soilGrain(p*.58)+.14*soilGrain(p*.119);
      float detail=(soilGrain(p*28.)-.5)*(1.-smoothstep(.011,.055,sampleSize));
      float bars=sin(p.x*5.7+p.y*1.4+5.*soilGrain(p*.62));
      float ripple=bars*(1.-smoothstep(.08,.45,sampleSize));
      diffuseColor.rgb*=coarse+.38*detail+.11*sand*ripple;
      diffuseColor.rgb*=mix(vec3(1.),vec3(.68,.59,.49),wet*.80);
    `);
  };
}
