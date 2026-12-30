// The Modelica model supplies basket altitude in metres. Three.js uses Y for up.
export async function createBalloonScene(THREE, host) {
    const renderer = new THREE.WebGLRenderer({ antialias: true });
    renderer.setPixelRatio(Math.min(devicePixelRatio, 2));
    renderer.outputColorSpace = THREE.SRGBColorSpace;
    host.appendChild(renderer.domElement);
    const scene = new THREE.Scene();
    const camera = new THREE.PerspectiveCamera(44, 1, 0.1, 1000);
    let disposed = false;
    const { horizon, balloon, flame, shadow, textures } = createBalloonWorld(THREE, scene, renderer, () => {
        if (!disposed) renderer.render(scene,camera);
    });
    const playBurner = audioLoop(host, 'burner.opus', 0.45);
    const playWind = audioLoop(host, 'wind.opus', 0.22);
    let isPlaying = false;
    function updateSound() {
        const audible = isPlaying && host.isConnected && !document.hidden;
        playWind(audible);
        playBurner(audible && flame.visible);
    }
    document.addEventListener('visibilitychange', updateSound);
    function draw(altitude, burning, playing) {
        if (disposed) return;
        isPlaying = Boolean(playing);
        balloon.position.y = altitude;
        flame.visible = burning;
        updateSound();
        const width = host.clientWidth || 640;
        const height = Math.round(Math.max(250, Math.min(440, width * 0.62)));
        if (renderer.domElement.style.width !== width + 'px' || renderer.domElement.style.height !== height + 'px') {
            renderer.setSize(width, height);
            camera.aspect = width / height;
            camera.updateProjectionMatrix();
        }
        camera.position.set(17, 7 + altitude * 0.55, 34);
        horizon.position.copy(camera.position);
        camera.lookAt(0, altitude + 10, 0);
        shadow.scale.set(6, 4.4, 1);
        shadow.position.set(3 + 0.4 * altitude, 0.1, 1);
        shadow.material.opacity = 0.17 / (1 + altitude / 9);
        renderer.render(scene, camera);
    }
    const observer = new ResizeObserver(() => { if (!disposed) draw(balloon.position.y, flame.visible, isPlaying); });
    observer.observe(host);
    const lifecycle = new MutationObserver(() => {
        if (host.isConnected) return;
        disposed = true;
        isPlaying = false;
        updateSound();
        document.removeEventListener('visibilitychange', updateSound);
        lifecycle.disconnect();
        observer.disconnect();
        scene.traverse(({ geometry, material }) => { geometry?.dispose(); material?.dispose(); });
        textures.forEach(map => map.dispose());
        renderer.dispose();
    });
    lifecycle.observe(document.body, { childList: true, subtree: true });
    return draw;
}

export function audioLoop(host, filename, volume) {
        const audio = new Audio();
        audio.preload = 'none';
        audio.loop = true;
        audio.volume = volume;
        audio.src = new URL(filename, import.meta.url).href;
        host.appendChild(audio);
        let requested = false;
        return (on) => {
            if (on === requested) return;
            requested = on;
            if (on) audio.play().catch(() => { /* The scene also works with browser audio blocked. */ });
            else audio.pause();
        };
}

export function createBalloonWorld(THREE, scene, renderer, onTexture) {
    scene.background = new THREE.Color(0xbacbd9);
    scene.fog = new THREE.FogExp2(0xb8b9a6, 0.003);
    const skyLight = new THREE.HemisphereLight(0xffeedb, 0x796e50, 1.65);
    const sun = new THREE.DirectionalLight(0xffdbad, 2);
    sun.position.set(-40, 24, 12);
    scene.add(skyLight, sun);

    const loader = new THREE.TextureLoader();
    const textures = [];
    function texture(file, repeat = 1) {
        const map = loader.load(new URL(file, import.meta.url).href, onTexture);
        map.colorSpace = THREE.SRGBColorSpace;
        map.wrapS = map.wrapT = THREE.RepeatWrapping;
        map.repeat.set(repeat, repeat);
        map.anisotropy = Math.min(4, renderer.capabilities.getMaxAnisotropy());
        textures.push(map);
        return map;
    }
    const sky = texture('sky.webp');
    // The image puts the distant ridge at 65% of its height. Align it with
    // the ground plane and keep the skyline fixed when the camera follows h.
    const dome = new THREE.SphereGeometry(750, 64, 48);
    const uv = dome.attributes.uv;
    for (let i = 0; i < uv.count; ++i) {
        const v = uv.getY(i);
        uv.setY(i, v < 0.5 ? v * 0.72 : 0.36 + (v - 0.5) * 1.28);
    }
    const horizon = new THREE.Mesh(dome, new THREE.MeshBasicMaterial({
        map: sky, side: THREE.BackSide, fog: false, depthWrite: false,
    }));
    horizon.renderOrder = -2;
    scene.add(horizon);
    // The meadow feathers into the distant farmland in the sky panorama.
    const grass = texture('meadow.webp', 100);
    const terrain = new THREE.PlaneGeometry(440, 440, 90, 90).rotateX(-Math.PI / 2);
    const ground = terrain.attributes.position;
    const colors = [];
    for (let i = 0; i < ground.count; ++i) {
        const x = ground.getX(i), z = ground.getZ(i);
        const distance = Math.hypot(x, z);
        const relief = 3.4 * Math.sin(x / 30) * Math.cos(z / 35) + Math.sin(z / 12);
        ground.setY(i, relief * Math.min(1, distance / 45) - 0.15);
        colors.push(1, 1, 1, 1 - THREE.MathUtils.smoothstep(distance, 40, 130));
    }
    terrain.setAttribute('color', new THREE.Float32BufferAttribute(colors, 4));
    terrain.computeVertexNormals();
    scene.add(new THREE.Mesh(terrain, new THREE.MeshStandardMaterial({
        map: grass, bumpMap: grass, bumpScale: 0.045, roughness: 0.98,
        vertexColors: true, transparent: true, depthWrite: false,
    })));

    const balloon = new THREE.Group();
    scene.add(balloon);
    // Pinch each gore at its load tape. Vertex colours follow the fabric panels.
    const radii = [[0.85, 2.8], [1.15, 3.6], [2.7, 5.4], [4.6, 8.0], [6.5, 11.3],
        [7.25, 14.0], [7.05, 16.1], [5.95, 18.1], [4.0, 19.65], [1.85, 20.45], [0.01, 20.6]];
    const profile = new THREE.SplineCurve(radii.map(([r, y]) => new THREE.Vector2(r, y)));
    const fabric = texture('ripstop.webp', 9);
    const panels = 20, steps = 8, rings = 51;
    const canopy = new THREE.LatheGeometry(profile.getPoints(rings - 1), panels * steps);
    const pos = canopy.attributes.position;
    const shades = ['#af3924', '#e36927', '#edab43', '#f5deab', '#185865'];
    const tint = new THREE.Color();
    const panelColors = [];
    for (let col = 0; col <= panels * steps; ++col) {
        const angle = col * Math.PI * 2 / (panels * steps);
        const rib = 0.965 + 0.035 * Math.sin(Math.PI * (col % steps) / steps);
        for (let row = 0; row < rings; ++row) {
            const i = col * rings + row;
            const radius = Math.hypot(pos.getX(i), pos.getZ(i)) * rib;
            pos.setXYZ(i, radius * Math.sin(angle), pos.getY(i), radius * Math.cos(angle));
            const panel = Math.floor(col / steps) % panels;
            tint.set(row < 5 ? '#603728' : shades[panel % shades.length]);
            panelColors.push(tint.r, tint.g, tint.b);
        }
    }
    canopy.setAttribute('color', new THREE.Float32BufferAttribute(panelColors, 3));
    canopy.computeVertexNormals();
    balloon.add(new THREE.Mesh(canopy, new THREE.MeshStandardMaterial({
        map: fabric, bumpMap: fabric, bumpScale: 0.025, roughness: 0.83,
        vertexColors: true, side: THREE.DoubleSide,
    })));

    const wicker = new THREE.MeshStandardMaterial({ color: 0xb6824b, roughness: 0.93 });
    const leather = new THREE.MeshStandardMaterial({ color: 0x50372b, roughness: 0.83 });
    const steel = new THREE.MeshStandardMaterial({ color: 0x92938e, metalness: 0.7, roughness: 0.4 });
    function box(w, h, d, y, material) {
        const mesh = new THREE.Mesh(new THREE.BoxGeometry(w, h, d), material);
        mesh.position.y = y;
        balloon.add(mesh);
    }
    box(1.75, 1.05, 1.3, 0.525, wicker);
    for (let i = 0; i <= 10; ++i) box(1.78, 0.032, 1.33, 0.08 + i * 0.092, wicker);
    box(1.84, 0.11, 1.38, 1.06, leather);
    box(0.65, 0.24, 0.5, 2.05, steel);
    for (const x of [-0.79, 0.79]) for (const z of [-0.57, 0.57]) {
        const low = new THREE.Vector3(x, 1.08, z), high = new THREE.Vector3(x * 1.4, 3.65, z * 1.4);
        const axis = high.clone().sub(low);
        const rope = new THREE.Mesh(new THREE.CylinderGeometry(0.027, 0.027, axis.length(), 6), leather);
        rope.position.copy(low).lerp(high, 0.5);
        rope.quaternion.setFromUnitVectors(new THREE.Vector3(0, 1, 0), axis.normalize());
        balloon.add(rope);
    }
    const flame = new THREE.Mesh(new THREE.ConeGeometry(0.18, 1.3, 12),
        new THREE.MeshBasicMaterial({ color: 0xffae39 }));
    flame.position.y = 2.8;
    balloon.add(flame);
    const shadow = new THREE.Mesh(new THREE.CircleGeometry(1, 48),
        new THREE.MeshBasicMaterial({ color: 0x312c1f, transparent: true, depthWrite: false }));
    shadow.rotation.x = -Math.PI / 2;
    shadow.renderOrder = 1;
    scene.add(shadow);

    return {horizon, balloon, canopy: balloon.children[0], flame, shadow, textures};
}
