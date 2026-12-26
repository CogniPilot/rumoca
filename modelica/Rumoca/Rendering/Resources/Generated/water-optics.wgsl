
fn rumoca_real_min(a: f32, b: f32) -> f32 { return select(select(b, a, ((b != b) || (a < b))), (a + b), ((a != a) && (b != b))); }
fn rumoca_real_max(a: f32, b: f32) -> f32 { return select(select(b, a, ((b != b) || (a > b))), (a + b), ((a != a) && (b != b))); }

// WGSL pow has no defined result for a negative base. A runtime Real
// exponent can still be an integer, e.g. a parameter set to -3.0.
fn rumoca_real_pow(base: f32, exponent: f32) -> f32 {
    if (exponent == 0.0) { return 1.0; }
    if (base < 0.0 && trunc(exponent) == exponent) {
        let magnitude = pow(-base, exponent);
        return select(magnitude, -magnitude, abs(exponent) % 2.0 == 1.0);
    }
    return pow(base, exponent);
}


const rumoca_p_count = 3;
const rumoca_y_count = 7;
const rumoca_y_chop = 2;
const rumoca_p_cosine = 2;
const rumoca_y_fade = 3;
const rumoca_y_fresnel = 5;
const rumoca_y_grazing = 4;
const rumoca_y_sceneWeight = 6;
const rumoca_p_slope = 1;
const rumoca_y_slopeBlend = 1;
const rumoca_p_speed = 0;
const rumoca_y_windBlend = 0;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[0]) - (1.8))) / (7.2))));
        y[0] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[1]) - (0.1))) / (0.24))));
        y[1] = next_0;
    }
    {
        let next_0 = ((1.0) - (rumoca_real_min(1.0, rumoca_real_max(0.0, p[2]))));
        y[4] = next_0;
    }
    {
        let next_0 = rumoca_real_max(((((y[0]) * (y[0]))) * (((3.0) - (((2.0) * (y[0])))))), ((((y[1]) * (y[1]))) * (((3.0) - (((2.0) * (y[1])))))));
        y[2] = next_0;
    }
    {
        let next_0 = ((0.02) + (((0.98) * (((y[4]) * (((((y[4]) * (y[4]))) * (((y[4]) * (y[4]))))))))));
        y[5] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((y[2]) - (0.9))) / (0.1))));
        y[3] = next_0;
    }
    {
        let next_0 = ((((1.0) - (((0.9) * (y[2]))))) * (((1.0) - (((((y[3]) * (y[3]))) * (((3.0) - (((2.0) * (y[3]))))))))));
        y[6] = next_0;
    }
    return y;
}
