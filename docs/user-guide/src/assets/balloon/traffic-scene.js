// The scenario's asset base is available in the guide's Three.js loading manager.
ctx.onInit = async api => {
    const url = api.THREE.DefaultLoadingManager.resolveURL('/assets/traffic.js');
    const { createFlight } = await import(url);
    const flight = createFlight(api);
    ctx.onFrame = flight.draw;
    ctx.onStop = flight.silence;
    ctx.onDispose = flight.dispose;
    ctx.maxFrameInterval = 0.20;
};
