import {Vector3} from '../../vendor/three.module.mjs';

export function controls(camera, canvas, layout, params, render, resize) {
  const [x,north] = layout.approach;
  const [bx,by] = layout.pickup;
  const [left,bottom,right,top]=layout.bounds;
  const midX=(left+right)*.5,midZ=-(bottom+top)*.5;
  const radiusFit=Math.hypot(right-left,top-bottom);
  const views = {
    overview: layout.turns ? [midX,.76,midZ,radiusFit*1.52,-.65,.53] : [midX,.68,.10,Math.max(9.3,radiusFit*1.15),-.57,.315],
    robot: [x,.75,-north, 4.08,1.09,.12],
    stairs: [midX+.8,.80,midZ, radiusFit*1.08,-1.07,.42],
    head:[x-.012,1.577,0,.55,2.36,.07],
    hand:[x+.102,.804,.257,.46,1.15,.09],
    lift: [bx,layout.landing[2]*2+layout.cartonSize[2]*.5+.052,-by,1.94,-.81,.22],
    grip: [bx,layout.landing[2]*2+layout.cartonSize[2]-layout.handhold[2]+.048,-by,.76,-.105,.05],
    handle: [bx,layout.landing[2]*2+layout.cartonSize[2]-layout.handhold[2],-by, .62,layout.yaw,.0],
    box: [bx,layout.landing[2]*2+layout.cartonSize[2]*.5,-by, Math.max(1.42,layout.cartonSize[2]*2.85),layout.yaw-.98,.39],
  };
  const buttons = [...document.querySelectorAll('[data-view]')];
  const state = new Vector3();
  let yaw, pitch, radius, view;
  function update() {
    const d = radius * Math.max(1, 1.65 / camera.aspect);
    camera.position.setFromSphericalCoords(d, Math.PI/2-pitch, yaw).add(state);
    camera.lookAt(state);
    render();
  }
  function choose(name) {
    view = name;
    const [x,y,z,d,a,p] = views[name];
    state.set(x,y,z);
    yaw = a;
    pitch = p;
    radius = d;
    for (const b of buttons) b.setAttribute('aria-pressed', String(b.dataset.view === view));
    update();
  }
  function size() {
    resize();
    const w=canvas.clientWidth,h=canvas.clientHeight;
    camera.aspect = w/h;
    if(params.get('view')==='lift'){
      const bottom=document.querySelector('nav').getBoundingClientRect().top;
      const top=document.querySelector('header').getBoundingClientRect().bottom;
      const offset=document.body.classList.contains('clean')?0:(h-bottom-top)/2;
      camera.setViewOffset(w,h,0,offset,w,h);
    }
    camera.updateProjectionMatrix();
  }
  size();
  choose(Object.hasOwn(views, params.get('view')) ? params.get('view') : 'overview');
  window.addEventListener('resize', () => { size(); update(); });
  for (const b of buttons) b.onclick = () => choose(b.dataset.view);
  canvas.onpointerdown = e => canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove = e => {
    if (!canvas.hasPointerCapture(e.pointerId)) return;
    yaw -= e.movementX*.007;
    pitch = Math.max(0,Math.min(1.54,pitch+e.movementY*.006));
    update();
  };
  canvas.onwheel = e => {
    e.preventDefault();
    radius = Math.max(.45,Math.min(22,radius*Math.exp(e.deltaY*.001)));
    update();
  };
  function hide() {
    document.body.classList.toggle('clean');
    if(params.get('view')==='lift'){ size(); update(); }
  }
  function fullscreen() { return document.fullscreenElement ? document.exitFullscreen() : document.documentElement.requestFullscreen(); }
  document.querySelector('#hide').onclick = hide;
  document.querySelector('#fullscreen').onclick = fullscreen;
  canvas.ondblclick = hide;
  const measures = document.querySelector('#measures');
  measures.onclick = () => {
    const box = document.querySelector('#dimensions');
    box.hidden = !box.hidden;
    measures.setAttribute('aria-pressed', String(!box.hidden));
    box.textContent = layout.steps.length+' steps · '+layout.steps[0][5]*2000+' mm rise · '+layout.steps[0][3]*2000+' mm tread · '+layout.cartonMass+' kg carton';
  };
  window.onkeydown = e => {
    if (e.ctrlKey || e.metaKey || e.altKey || e.repeat) return;
    const key = e.key.toLowerCase();
    if (key === 'h') hide();
    if (key === 'f') fullscreen();
    if (key === 'd') measures.click();
    if (buttons[Number(key)-1]) buttons[Number(key)-1].click();
  };
}
