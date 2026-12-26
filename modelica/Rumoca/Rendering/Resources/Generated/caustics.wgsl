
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


const rumoca_p_count = 6;
const rumoca_y_count = 12;
const rumoca_y_cosIncoming = 2;
const rumoca_y_cosTransmitted = 3;
const rumoca_p_depth = 5;
const rumoca_y_east = 9;
const rumoca_y_incidence = 11;
const rumoca_y_normalLength = 1;
const rumoca_y_normalTerm = 4;
const rumoca_y_north = 10;
const rumoca_y_pReflection = 8;
const rumoca_y_rayLength = 6;
const rumoca_p_slopeEast = 3;
const rumoca_p_slopeNorth = 4;
const rumoca_y_sReflection = 7;
const rumoca_p_sunEast = 0;
const rumoca_p_sunNorth = 1;
const rumoca_p_sunUp = 2;
const rumoca_y_transmittedUp = 5;
const rumoca_y_waterIndex = 0;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = 1.333;
        y[0] = next_0;
    }
    {
        let next_0 = sqrt(((((1.0) + (((p[3]) * (p[3]))))) + (((p[4]) * (p[4])))));
        y[1] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((p[2]) - (((p[3]) * (p[0]))))) - (((p[4]) * (p[1]))))) / (y[1]))));
        y[2] = next_0;
    }
    {
        let next_0 = sqrt(((1.0) - (((((1.0) - (((y[2]) * (y[2]))))) / (1.776889)))));
        y[3] = next_0;
    }
    {
        let next_0 = ((((((y[2]) / (1.333))) - (y[3]))) / (y[1]));
        y[4] = next_0;
    }
    {
        let next_0 = ((((y[2]) - (((1.333) * (y[3]))))) / (((y[2]) + (((1.333) * (y[3]))))));
        y[7] = next_0;
    }
    {
        let next_0 = ((((((1.333) * (y[2]))) - (y[3]))) / (((((1.333) * (y[2]))) + (y[3]))));
        y[8] = next_0;
    }
    {
        let next_0 = (((-(((p[2]) / (1.333))))) + (y[4]));
        y[5] = next_0;
    }
    {
        let next_0 = ((y[2]) * (((1.0) - (((0.5) * (((((y[7]) * (y[7]))) + (((y[8]) * (y[8]))))))))));
        y[11] = next_0;
    }
    {
        let next_0 = ((rumoca_real_max(0.0, p[5])) / (rumoca_real_max(0.0001, (-(y[5])))));
        y[6] = next_0;
    }
    {
        let next_0 = ((y[6]) * ((((-(((p[0]) / (1.333))))) - (((y[4]) * (p[3]))))));
        y[9] = next_0;
    }
    {
        let next_0 = ((y[6]) * ((((-(((p[1]) / (1.333))))) - (((y[4]) * (p[4]))))));
        y[10] = next_0;
    }
    return y;
}
