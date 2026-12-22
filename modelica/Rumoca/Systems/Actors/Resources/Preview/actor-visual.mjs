// The FMU supplies the root pose and animation state for both walkers and vehicle riders.
import {AnimationMixer, Group, Quaternion} from './vendor/three.module.mjs';
import {poseToScene} from './frames.mjs';

export const animationFields = ['distance','speed','seated','hike'];

export function createActorVisual(gltf, height = 1.72, look = [1,1,1,1]) {
  const root = new Group();
  const skin = gltf.scene;
  root.add(skin);
  // The character's glTF forward is +Z. Forward in the simulator's Y-up scene is +X.
  skin.rotation.y = Math.PI / 2;
  skin.scale.setScalar(height / skin.userData.stature);
  const deckColors = [0x397278,0xb38942,0x834052,0x52677d,0x66734b];
  skin.traverse(node => {
    if (!node.isMesh) return;
    node.castShadow = true;
    if (['T-shirt','Crewneck'].includes(node.material.name)) node.material.color.setHex(deckColors[look[2]-1]);
    if (node.material.name === 'Binding') node.material.color.setHex(deckColors[look[2]-1]).multiplyScalar(.72);
    if (node.name.startsWith('Hair_')) node.visible = look[3] !== 2;
  });
  const mixer = new AnimationMixer(skin);
  const clip = name => {
    const action = mixer.clipAction(gltf.animations.find(anim => anim.name === name));
    action.play();
    action.paused = true;
    return action;
  };
  const idle = clip('Idle_FoldArms_Loop'), walk = clip('Walk');
  const sit = clip('Sit'), hiking = clip('Hike');
  const actions = [idle,walk,sit,hiking];
  const weights = [1,0,0,0];
  const previous = new Quaternion();
  let initialized = false;

  function update(pose, [distance, speed, seated, hike], seconds) {
    previous.copy(root.quaternion);
    poseToScene(pose, root);
    const turn = 1-Math.exp(-seconds/.11);
    if (initialized && !seated) root.quaternion.slerp(previous,1-turn);
    const moving = Math.min(1,Math.max(0,speed/.5));
    const target = seated ? [0,0,1-hike,hike] : [1-moving,moving,0,0];
    const blend = initialized ? 1-Math.exp(-seconds/.18) : 1;
    idle.time = (idle.time + seconds) % idle.getClip().duration;
    // One complete cycle of the source root-motion walk travels 1.30 metres.
    walk.time = ((distance / (1.30*height/1.72)) % 1) * walk.getClip().duration;
    actions.forEach((action,i) => {
      weights[i] += (target[i]-weights[i])*blend;
      action.setEffectiveWeight(weights[i]);
    });
    mixer.update(0);
    initialized = true;
  }
  return {root, update};
}
