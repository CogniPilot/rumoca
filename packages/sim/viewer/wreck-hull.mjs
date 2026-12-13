import T from './vendor/three-browser.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';

export async function loadWreckHull(id, surface='survey') {
  const file = surface==='survey' ? 'dive.glb' : 'cfd-wall.glb';
  const {scene} = await new GLTFLoader().loadAsync(new URL('./assets/red-sea/'+id+'/'+file, import.meta.url).href);
  scene.rotation.x = Math.PI/2;
  scene.traverse(part => {
    if (!part.isMesh) return;
    if (!part.geometry.hasAttribute('normal')) part.geometry.computeVertexNormals();
    for(const material of [].concat(part.material)){
      material.transparent=false;material.depthWrite=true;material.opacity=1;material.side=T.DoubleSide;
    }
    if (surface==='wall') {
      part.material.color.setHex(0x8aadae);
      part.material.roughness = 1;
    }
  });
  return scene;
}

export function hullMaterials(root) {
  const materials = new Set();
  root.traverse(part => { if (part.isMesh) for (const m of [].concat(part.material)) materials.add(m); });
  return materials;
}

// Blend two depth-correct images. A foreground streamline has the same color
// in both images, while a streamline behind the hull fades with the slider.
export function wreckRenderer(renderer){
  const size=new T.Vector2(),origin=new T.Vector2();
  const overlay=new T.Scene(),camera=new T.Camera();
  const material=new T.ShaderMaterial({
    uniforms:{image:{value:null},weight:{value:1}},
    vertexShader:'varying vec2 coord; void main(){coord=uv;gl_Position=vec4(position.xy,0.,1.);}',
    fragmentShader:'uniform sampler2D image; uniform float weight; varying vec2 coord; void main(){gl_FragColor=vec4(texture2D(image,coord).rgb,weight);}',
    transparent:true,depthTest:false,depthWrite:false,
  });
  const quad=new T.Mesh(new T.PlaneGeometry(2,2),material);quad.frustumCulled=false;
  overlay.add(quad);
  let image;
  return (scene,view,hull,transparency)=>{
    if(!hull?.visible||transparency===0){renderer.render(scene,view);return;}
    if(transparency<1){
      renderer.getDrawingBufferSize(size);
      if(!image||image.image.width!==size.x||image.image.height!==size.y){
        image?.dispose();
        image=new T.FramebufferTexture(size.x,size.y);
        material.uniforms.image.value=image;
      }
      // Capture the resolved display pixels, including MSAA coverage on each
      // thin line. Both endpoints use the same camera, lights and color space.
      renderer.render(scene,view);
      renderer.copyFramebufferToTexture(origin,image);
    }
    hull.visible=false;
    try{renderer.render(scene,view);}finally{hull.visible=true;}
    if(transparency<1){
      material.uniforms.weight.value=1-transparency;
      const clear=renderer.autoClear;renderer.autoClear=false;
      try{renderer.render(overlay,camera);}finally{renderer.autoClear=clear;}
    }
  };
}
