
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


const rumoca_p_count = 8;
const rumoca_y_count = 20;
const rumoca_y_blue = 19;
const rumoca_y_day = 1;
const rumoca_y_daylight = 16;
const rumoca_y_dayPhase = 0;
const rumoca_y_diskPhase = 8;
const rumoca_y_dusk = 3;
const rumoca_y_duskPhase = 2;
const rumoca_p_footprint = 7;
const rumoca_y_green = 18;
const rumoca_y_height = 4;
const rumoca_y_lunar = 13;
const rumoca_y_lunarLogCosine = 12;
const rumoca_y_lunarVisible = 11;
const rumoca_p_moonlight = 6;
const rumoca_y_night = 14;
const rumoca_p_rayEast = 0;
const rumoca_p_rayNorth = 1;
const rumoca_p_rayUp = 2;
const rumoca_y_red = 17;
const rumoca_y_solar = 10;
const rumoca_y_solarCosine = 5;
const rumoca_y_solarDistance = 6;
const rumoca_y_solarEdge = 7;
const rumoca_y_solarVisible = 9;
const rumoca_p_sunEast = 3;
const rumoca_p_sunNorth = 4;
const rumoca_y_sunset = 15;
const rumoca_p_sunUp = 5;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[5]) + (0.12))) / (0.3))));
        y[0] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((abs(p[5])) - (0.03))) / (0.45))));
        y[2] = next_0;
    }
    {
        let next_0 = ((1.0) - (exp((-(((3.6) * (rumoca_real_pow(rumoca_real_max(0.0, p[2]), 0.83))))))));
        y[4] = next_0;
    }
    {
        let next_0 = rumoca_real_max(1e-20, rumoca_real_min(1.0, ((((((p[0]) * (p[3]))) + (((p[1]) * (p[4]))))) + (((p[2]) * (p[5]))))));
        y[5] = next_0;
    }
    {
        let next_0 = rumoca_real_max(5e-5, ((0.5) * (p[7])));
        y[7] = next_0;
    }
    {
        let next_0 = select((0.0), (1.0), (select((0.0), (select(0.0, 1.0, (p[2]) >= (0.0))), (select(0.0, 1.0, (p[5]) > (0.0))) != 0.0)) != 0.0);
        y[9] = next_0;
    }
    {
        let next_0 = log(rumoca_real_max(1e-20, rumoca_real_min(1.0, (-(((((((p[0]) * (p[3]))) + (((p[1]) * (p[4]))))) + (((p[2]) * (p[5])))))))));
        y[12] = next_0;
    }
    {
        let next_0 = select((0.0), (1.0), (select((0.0), (select(0.0, 1.0, (p[2]) > (0.0))), (select(0.0, 1.0, (p[5]) < (0.0))) != 0.0)) != 0.0);
        y[11] = next_0;
    }
    {
        let next_0 = ((((y[0]) * (y[0]))) * (((3.0) - (((2.0) * (y[0]))))));
        y[1] = next_0;
    }
    {
        let next_0 = ((1.0) - (((((y[2]) * (y[2]))) * (((3.0) - (((2.0) * (y[2]))))))));
        y[3] = next_0;
    }
    {
        let next_0 = sqrt(rumoca_real_max(0.0, ((2.0) * (((1.0) - (y[5]))))));
        y[6] = next_0;
    }
    {
        let next_0 = ((((y[11]) * (p[6]))) * (((((0.12) * (exp(((160.0) * (y[12])))))) + (((0.85) * (exp(((48000.0) * (y[12])))))))));
        y[13] = next_0;
    }
    {
        let next_0 = ((((1.0) - (y[1]))) * (((0.13) + (((0.87) * (p[6]))))));
        y[14] = next_0;
    }
    {
        let next_0 = ((y[1]) * (y[3]));
        y[15] = next_0;
    }
    {
        let next_0 = ((y[1]) * (((1.0) - (y[3]))));
        y[16] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((0.00465) + (y[7]))) - (y[6]))) / (((2.0) * (y[7]))))));
        y[8] = next_0;
    }
    {
        let next_0 = ((y[9]) * (((((((0.3) * (exp(((64.0) * (log(y[5]))))))) + (((0.6) * (exp(((1600.0) * (log(y[5]))))))))) + (((((1.4) * (((y[8]) * (y[8]))))) * (((3.0) - (((2.0) * (y[8]))))))))));
        y[10] = next_0;
    }
    {
        let next_0 = ((((((((((1.0) - (y[4]))) * (((((((0.115) * (y[14]))) + (((0.74) * (y[16]))))) + (y[15]))))) + (((y[4]) * (((((((0.031) * (y[14]))) + (((0.23) * (y[16]))))) + (((0.55) * (y[15]))))))))) + (y[10]))) + (((0.67) * (y[13]))));
        y[17] = next_0;
    }
    {
        let next_0 = ((((((((((1.0) - (y[4]))) * (((((((0.17) * (y[14]))) + (((0.82) * (y[16]))))) + (((0.64) * (y[15]))))))) + (((y[4]) * (((((((0.06) * (y[14]))) + (((0.46) * (y[16]))))) + (((0.48) * (y[15]))))))))) + (((0.88) * (y[10]))))) + (((0.78) * (y[13]))));
        y[18] = next_0;
    }
    {
        let next_0 = ((((((((((1.0) - (y[4]))) * (((((((0.25) * (y[14]))) + (((0.89) * (y[16]))))) + (((0.42) * (y[15]))))))) + (((y[4]) * (((((((0.13) * (y[14]))) + (((0.72) * (y[16]))))) + (((0.59) * (y[15]))))))))) + (((0.74) * (y[10]))))) + (((0.97) * (y[13]))));
        y[19] = next_0;
    }
    return y;
}
