// A model declares surface properties and names the textures supplied by its
// presentation. The adapters share the bound properties and use their own shaders.
const basePrograms = new WeakMap();

export function applySurfaceAppearance(material, declaration, textures) {
  const {wovenFabric = false, print} = declaration;
  const appearance = {
    wovenFabric,
    print: print && {map: textures[print.texture], uv: print.uv},
  };
  if (print && !appearance.print.map) throw new Error('Missing surface print texture ' + print.texture);
  if (print && (!Array.isArray(print.uv) || print.uv.length !== 4 ||
      !print.uv.every(Number.isFinite) || print.uv[2] <= 0 || print.uv[3] <= 0)) {
    throw new Error('Surface print requires a UV origin and positive width and height');
  }
  if (!basePrograms.has(material)) {
    basePrograms.set(material, {shader: material.onBeforeCompile, key: material.customProgramCacheKey()});
  }
  const base = basePrograms.get(material);
  material.userData.surfaceAppearance = appearance;
  material.onBeforeCompile = (shader, renderer) => {
    base.shader.call(material, shader, renderer);
    if (wovenFabric) shadeWovenFabric(shader);
    if (appearance.print) bindSurfacePrint(shader, appearance.print);
  };
  material.customProgramCacheKey = () => `${base.key}/surface-appearance-${wovenFabric}-${Boolean(print)}`;
  material.needsUpdate = true;
}

function bindSurfacePrint(shader, {map, uv}) {
  shader.uniforms.surfacePrint = {value: map};
  shader.uniforms.surfacePrintUv = {value: uv};
  shader.vertexShader = shader.vertexShader
    .replace('#include <uv_pars_vertex>', '#include <uv_pars_vertex>\nvarying vec2 vSurfacePrintUv;')
    .replace('#include <uv_vertex>', '#include <uv_vertex>\nvSurfacePrintUv = uv;');
  shader.fragmentShader = 'uniform sampler2D surfacePrint;\nuniform vec4 surfacePrintUv;\nvarying vec2 vSurfacePrintUv;\n'
    + shader.fragmentShader.replace('#include <map_fragment>', `#include <map_fragment>
      vec2 printUV=(vSurfacePrintUv-surfacePrintUv.xy)/surfacePrintUv.zw;
      if(all(greaterThanEqual(printUV,vec2(0.)))&&all(lessThanEqual(printUV,vec2(1.)))){
        printUV.x=gl_FrontFacing?printUV.x:1.-printUV.x;
        vec4 ink=texture2D(surfacePrint,printUV);
        diffuseColor.rgb=mix(diffuseColor.rgb,ink.rgb,ink.a);
      }`);
}

function shadeWovenFabric(shader) {
  shader.fragmentShader = shader.fragmentShader.replace('#include <roughnessmap_fragment>', `#include <roughnessmap_fragment>
    float fabricCoverage = smoothstep(0.43, 0.92, diffuseColor.a);
    float fabricHeight = texture2D(bumpMap,vBumpMapUv).r;
    diffuseColor.rgb *= 1.0 + fabricCoverage * clamp((fabricHeight - .87)*1.85,-.5,.24);
    roughnessFactor = mix(0.23, roughnessFactor, fabricCoverage);`)
    .replace('#include <opaque_fragment>', `
    #if NUM_DIR_LIGHTS > 0
      float backlight=max(0.,-dot(normal,directionalLights[0].direction));
      float windowLight=fabricCoverage*smoothstep(.57,.91,fabricHeight);
      outgoingLight+=.095*windowLight*backlight*diffuseColor.rgb*directionalLights[0].color;
    #endif
    #include <opaque_fragment>`);
}
