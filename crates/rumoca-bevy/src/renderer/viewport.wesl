import bevy_pbr::render::mesh_view_bindings::view;

// MODEL_KERNELS

struct Vertex {
    point_u: vec4<f32>,
    normal_v: vec4<f32>,
    color: vec4<f32>,
}

struct Node {
    low: vec3<f32>,
    step_count: u32,
    high: vec3<f32>,
    first: u32,
}

struct Instance {
    local_from_world: mat4x4<f32>,
    tint: vec4<f32>,
    // Mesh root, color layer, alpha cutoff (negative for glass) and emission.
    parameters: vec4<f32>,
}

struct Ray {
    origin: vec3<f32>,
    direction: vec3<f32>,
    reciprocal: vec3<f32>,
}

struct Hit {
    distance: f32,
    object_id: u32,
    face: u32,
    weights: vec3<f32>,
}

@group(constants::MATERIAL_BIND_GROUP) @binding(0) var<uniform> sun: vec4<f32>;
@group(constants::MATERIAL_BIND_GROUP) @binding(1) var<storage, read> vertices: array<Vertex>;
@group(constants::MATERIAL_BIND_GROUP) @binding(2) var<storage, read> faces: array<vec4<u32>>;
@group(constants::MATERIAL_BIND_GROUP) @binding(3) var<storage, read> geometry: array<Node>;
@group(constants::MATERIAL_BIND_GROUP) @binding(4) var<storage, read> instances: array<Instance>;
@group(constants::MATERIAL_BIND_GROUP) @binding(5) var<storage, read> scene_tree: array<Node>;
@group(constants::MATERIAL_BIND_GROUP) @binding(6) var colors: texture_2d_array<f32>;
@group(constants::MATERIAL_BIND_GROUP) @binding(7) var color_sampler: sampler;

@vertex
fn vertex(@location(0) point: vec3<f32>) -> @builtin(position) vec4<f32> {
    return vec4<f32>(point.xy, 0.00000001, 1.0);
}

fn atmosphere(direction: vec3<f32>) -> vec3<f32> {
    var p: array<f32, sky_p_count>;
    p[sky_p_rayEast] = direction.x;
    p[sky_p_rayNorth] = -direction.z;
    p[sky_p_rayUp] = direction.y;
    p[sky_p_sunEast] = sun.x;
    p[sky_p_sunNorth] = -sun.z;
    p[sky_p_sunUp] = sun.y;
    p[sky_p_footprint] = 1.0 / view.viewport.w;
    p[sky_p_moonlight] = 1.0;
    let sky = sky_evaluate(p, 0.0);
    return pow(max(vec3<f32>(0.0), vec3<f32>(sky[sky_y_red], sky[sky_y_green], sky[sky_y_blue])), vec3<f32>(2.2));
}

fn ray(origin: vec3<f32>, direction: vec3<f32>) -> Ray {
    let safe = select(direction, vec3<f32>(1e-20), abs(direction) < vec3<f32>(1e-20));
    return Ray(origin, direction, 1.0 / safe);
}

fn intersects(r: Ray, node: Node, limit: f32) -> bool {
    let a = (node.low - r.origin) * r.reciprocal;
    let b = (node.high - r.origin) * r.reciprocal;
    let lo = min(a, b);
    let hi = max(a, b);
    return max(0.0, max(lo.x, max(lo.y, lo.z))) <= min(limit, min(hi.x, min(hi.y, hi.z)));
}

fn triangle(r: Ray, face: vec3<u32>) -> vec3<f32> {
    let a = vertices[face.x].point_u.xyz;
    let b = vertices[face.y].point_u.xyz;
    let c = vertices[face.z].point_u.xyz;
    var p: array<f32, triangle_p_count>;
    p[triangle_p_ox] = r.origin.x;
    p[triangle_p_oy] = r.origin.y;
    p[triangle_p_oz] = r.origin.z;
    p[triangle_p_dx] = r.direction.x;
    p[triangle_p_dy] = r.direction.y;
    p[triangle_p_dz] = r.direction.z;
    p[triangle_p_ax] = a.x;
    p[triangle_p_ay] = a.y;
    p[triangle_p_az] = a.z;
    p[triangle_p_bx] = b.x;
    p[triangle_p_by] = b.y;
    p[triangle_p_bz] = b.z;
    p[triangle_p_cx] = c.x;
    p[triangle_p_cy] = c.y;
    p[triangle_p_cz] = c.z;
    let result = triangle_evaluate(p, 0.0);
    return vec3<f32>(result[triangle_y_distance], result[triangle_y_weightB], result[triangle_y_weightC]);
}

fn base_color(item: Instance, hit: Hit) -> vec4<f32> {
    let indices = faces[hit.face];
    let a = vertices[indices.x];
    let b = vertices[indices.y];
    let c = vertices[indices.z];
    let w = hit.weights;
    let tint = (a.color * w.x + b.color * w.y + c.color * w.z) * item.tint;
    if (item.parameters.y == 0.0) { return tint; }
    let u = dot(w, vec3<f32>(a.point_u.w, b.point_u.w, c.point_u.w));
    let v = dot(w, vec3<f32>(a.normal_v.w, b.normal_v.w, c.normal_v.w));
    return tint * textureSampleLevel(colors, color_sampler, vec2<f32>(u,v), i32(item.parameters.y), 0.0);
}

fn trace_instance(r: Ray, id: u32, closest: Hit, any_hit: bool) -> Hit {
    let obj = instances[id];
    let local_ray = ray((obj.local_from_world * vec4<f32>(r.origin, 1.0)).xyz,
                        (obj.local_from_world * vec4<f32>(r.direction, 0.0)).xyz);
    var result = closest;
    var i = u32(obj.parameters.x);
    let last = geometry[i].step_count >> 4u;
    while (i < last) {
        let node = geometry[i];
        let count = node.step_count & 15u;
        if (!intersects(local_ray, node, result.distance)) {
            i = node.step_count >> 4u;
            continue;
        }
        for (var f = node.first; f < node.first + count; f++) {
            let t = triangle(local_ray, faces[f].xyz);
            if (t.x >= result.distance) { continue; }
            let found = Hit(t.x, id, f, vec3<f32>(1.0 - t.y - t.z, t.y, t.z));
            if (obj.parameters.z != 0.0 && base_color(obj, found).a < abs(obj.parameters.z)) { continue; }
            if (any_hit && obj.parameters.z < 0.0) { continue; }
            result = found;
            if (any_hit) { return found; }
        }
        i++;
    }
    return result;
}

fn trace(r: Ray, limit: f32, any_hit: bool) -> Hit {
    var result = Hit(limit, 0u, 0u, vec3<f32>(0.0));
    var i = 0u;
    let last = scene_tree[0].step_count >> 4u;
    while (i < last) {
        let node = scene_tree[i];
        let count = node.step_count & 15u;
        if (!intersects(r, node, result.distance)) {
            i = node.step_count >> 4u;
            continue;
        }
        for (var j = node.first; j < node.first + count; j++) {
            result = trace_instance(r, j, result, any_hit);
            if (any_hit && result.distance < limit) { return result; }
        }
        i++;
    }
    return result;
}

fn normal_at(hit: Hit, item: Instance) -> vec3<f32> {
    let indices = faces[hit.face];
    let a = vertices[indices.x];
    let b = vertices[indices.y];
    let c = vertices[indices.z];
    let w = hit.weights;
    var normal = a.normal_v.xyz*w.x + b.normal_v.xyz*w.y + c.normal_v.xyz*w.z;
    if (dot(normal, normal) < 1e-10) {
        normal = cross(b.point_u.xyz-a.point_u.xyz, c.point_u.xyz-a.point_u.xyz);
    }
    return normalize((vec4<f32>(normal, 0.0) * item.local_from_world).xyz);
}

fn shade_hit(r: Ray, hit: Hit, sky: vec3<f32>) -> vec4<f32> {
    let item = instances[hit.object_id];
    let point = r.origin + hit.distance * r.direction;
    let n = normal_at(hit, item);
    let normal = select(n, -n, dot(n, r.direction) > 0.0);
    var facing = dot(normal, sun.xyz);
    if (facing > 0.0) {
        let bias = max(0.001, hit.distance * 0.00002);
        let shadow = trace(ray(point + normal * bias, sun.xyz), 600.0, true);
        if (shadow.distance < 600.0) { facing = 0.0; }
    }
    let base = base_color(item, hit);
    var color = shade_modelica(base.rgb, normal, facing, item.parameters.w, point);
    var alpha = 1.0;
    if (item.parameters.z < 0.0) {
        let fresnel = 0.04 + 0.96 * pow(1.0 - clamp(dot(-r.direction, normal), 0.0, 1.0), 5.0);
        color = mix(color, atmosphere(reflect(r.direction, normal)), fresnel);
        alpha = mix(base.a, 1.0, fresnel);
    }
    return vec4<f32>(mix(color, sky, smoothstep(2000.0, 22000.0, hit.distance)), alpha);
}

@fragment
fn fragment(@builtin(position) pixel: vec4<f32>) -> @location(0) vec4<f32> {
    let uv = (pixel.xy - view.viewport.xy) / view.viewport.zw;
    let clip = uv * vec2<f32>(2.0, -2.0) + vec2<f32>(-1.0, 1.0);
    let p = view.view_from_clip * vec4<f32>(clip, 1.0, 1.0);
    let direction = normalize((view.world_from_view * vec4<f32>(p.xyz / p.w, 0.0)).xyz);
    let sky = atmosphere(direction);
    if (sun.w < 0.5) { return vec4<f32>(sky, 1.0); }
    var r = ray(view.world_position, direction);
    var color = vec3<f32>(0.0);
    var transmission = 1.0;
    for (var layer = 0u; layer < 3u; layer++) {
        let hit = trace(r, 22000.0, false);
        if (hit.distance >= 22000.0) { break; }
        let surface = shade_hit(r, hit, sky);
        color += transmission * surface.a * surface.rgb;
        transmission *= 1.0 - surface.a;
        if (transmission < 0.01) { break; }
        r.origin += direction * (hit.distance + max(0.0005, hit.distance * 1e-6));
    }
    return vec4<f32>(color + transmission * sky, 1.0);
}
