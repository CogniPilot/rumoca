// Camera yaw is measured eastward from north. Movement is relative to the view.
export function actorControls(canvas, cameraButton) {
  const pressed = new Set();
  const motion = ['w','a','s','d','q','e','arrowup','arrowleft','arrowdown','arrowright'];
  let firstPerson = false, yaw = 0, pitch = 0;
  function toggle() {
    firstPerson = !firstPerson;
    cameraButton.textContent = firstPerson ? 'Third person (V)' : 'First person (V)';
    if (!firstPerson && document.pointerLockElement === canvas) document.exitPointerLock();
    cameraButton.blur();
  }
  cameraButton.addEventListener('click', toggle);
  window.addEventListener('keydown', event => {
    if (document.querySelector('dialog[open]') || event.target.closest?.('input,select,textarea') ||
        event.ctrlKey || event.metaKey || event.altKey) return;
    const key = event.key.toLowerCase();
    if (key === 'v' && !event.repeat) toggle();
    if (motion.includes(key)) { pressed.add(key); event.preventDefault(); }
  });
  window.addEventListener('keyup', event => pressed.delete(event.key.toLowerCase()));
  window.addEventListener('blur', () => pressed.clear());
  canvas.addEventListener('click', () => {
    if (firstPerson && !document.pointerLockElement) canvas.requestPointerLock?.()?.catch?.(()=>{});
  });
  canvas.addEventListener('pointermove', event => {
    if (document.pointerLockElement !== canvas && !(event.buttons & 1)) return;
    yaw += event.movementX*.003;
    pitch = Math.max(-1.35, Math.min(1.35, pitch-event.movementY*.003));
  });
  const down = (...keys) => Number(keys.some(key => pressed.has(key)));
  return {
    clear: () => pressed.clear(),
    move(dt) {
      yaw+=dt*1.9*(down('d','arrowright')-down('a','arrowleft'));
      const forward = down('w','arrowup')-down('s','arrowdown');
      const right = down('e')-down('q');
      const speed = 1.6 / Math.max(1, Math.hypot(forward,right));
      return [speed*(forward*Math.sin(yaw)+right*Math.cos(yaw)),
              speed*(forward*Math.cos(yaw)-right*Math.sin(yaw)),Math.PI/2-yaw];
    },
    place(camera, root) {
      const {x,y,z} = root.position;
      root.visible = !firstPerson;
      if (firstPerson) {
        camera.position.set(x,y+.936*root.userData.stature,z);
        camera.rotation.order='YXZ';
        camera.rotation.set(pitch,-yaw,0);
      } else {
        camera.position.set(x-4.7*Math.sin(yaw),y+3.15,z+4.7*Math.cos(yaw));
        camera.lookAt(x,y+.95,z);
      }
    }
  };
}
