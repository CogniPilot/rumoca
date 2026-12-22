// The FMU supplies the root pose and animation state for both walkers and vehicle riders.
import {AnimationMixer, Group} from './vendor/three.module.mjs';
import {poseToScene} from './frames.mjs';

export const animationFields = ['distance','speed','seated','hike'];

export function createActorVisual(gltf, height = 1.72) {
  const root = new Group();
  const skin = gltf.scene;
  root.add(skin);
  // The character's glTF forward is +Z. Forward in the simulator's Y-up scene is +X.
  skin.rotation.y = Math.PI / 2;
  skin.scale.setScalar(height / skin.userData.stature);
  skin.traverse(node => { if (node.isMesh) node.castShadow = true; });
  const mixer = new AnimationMixer(skin);
  const clip = name => {
    const action = mixer.clipAction(gltf.animations.find(anim => anim.name === name));
    action.play();
    action.paused = true;
    return action;
  };
  const idle = clip('Idle_FoldArms_Loop'), walk = clip('Walk');
  const sit = clip('Sit'), hiking = clip('Hike');
  let walkingWeight = 0;

  function update(pose, [distance, speed, seated, hike], seconds) {
    poseToScene(pose, root);
    walkingWeight += ((speed > .025 ? 1 : 0) - walkingWeight) * (1-Math.exp(-seconds/.12));
    const standing = seated ? 0 : 1;
    idle.time = (idle.time + seconds) % idle.getClip().duration;
    walk.time = ((distance / 2.4) % 1) * walk.getClip().duration;
    idle.setEffectiveWeight(standing*(1-walkingWeight));
    walk.setEffectiveWeight(standing*walkingWeight);
    sit.setEffectiveWeight((1-standing)*(1-hike));
    hiking.setEffectiveWeight((1-standing)*hike);
    mixer.update(0);
  }
  return {root, update};
}
