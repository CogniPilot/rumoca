fn shade_modelica(rgb: vec3<f32>, n: vec3<f32>, facing: f32, emission: f32, pos: vec3<f32>) -> vec3<f32> {
    var p: array<f32, surface_p_count>;
    p[surface_p_red] = rgb.r;
    p[surface_p_green] = rgb.g;
    p[surface_p_blue] = rgb.b;
    p[surface_p_normalUp] = n.y;
    p[surface_p_facing] = facing;
    p[surface_p_emission] = emission;
    p[surface_p_east] = pos.x;
    p[surface_p_north] = -pos.z;
    let y = surface_evaluate(p, 0.0);
    let display = vec3<f32>(y[surface_y_outRed], y[surface_y_outGreen], y[surface_y_outBlue]);
    return pow(max(display, vec3<f32>(0.0)), vec3<f32>(2.2));
}
