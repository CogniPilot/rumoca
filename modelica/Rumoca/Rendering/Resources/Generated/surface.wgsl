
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


const rumoca_p_count = 21;
const rumoca_y_count = 24;
const rumoca_y_ambient = 6;
const rumoca_p_blue = 2;
const rumoca_y_caustics = 13;
const rumoca_y_dryBand = 1;
const rumoca_p_east = 12;
const rumoca_p_emission = 5;
const rumoca_y_fabric = 17;
const rumoca_y_fabricAmount = 18;
const rumoca_p_fabricHeight = 16;
const rumoca_y_fabricLight = 19;
const rumoca_p_fabricOpacity = 15;
const rumoca_p_facing = 4;
const rumoca_p_green = 1;
const rumoca_y_illumination = 0;
const rumoca_p_lampLight = 11;
const rumoca_y_materialBlue = 5;
const rumoca_y_materialGreen = 4;
const rumoca_y_materialRed = 3;
const rumoca_p_normalUp = 3;
const rumoca_p_north = 13;
const rumoca_p_objectDepth = 9;
const rumoca_y_outBlue = 23;
const rumoca_y_outGreen = 22;
const rumoca_y_outRed = 21;
const rumoca_y_phaseA = 14;
const rumoca_y_phaseB = 15;
const rumoca_y_phaseC = 16;
const rumoca_p_printBlue = 19;
const rumoca_p_printCoverage = 20;
const rumoca_p_printGreen = 18;
const rumoca_p_printRed = 17;
const rumoca_p_red = 0;
const rumoca_y_sandLight = 2;
const rumoca_p_sandWeight = 6;
const rumoca_p_shoreElevation = 7;
const rumoca_y_thinLight = 20;
const rumoca_y_transmission = 7;
const rumoca_y_waterColor = 10;
const rumoca_p_waterLight = 10;
const rumoca_p_waterPath = 8;
const rumoca_p_waveTime = 14;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[15]) - (0.43))) / (0.49))));
        y[17] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[7]) - (0.03))) / (0.57))));
        y[1] = next_0;
    }
    {
        let next_0 = ((((((4.8) * (p[12]))) + (((2.2) * (p[13]))))) - (((2.1) * (p[14]))));
        y[14] = next_0;
    }
    {
        let next_0 = ((((((1.5) * (p[12]))) - (((5.3) * (p[13]))))) - (((1.7) * (p[14]))));
        y[15] = next_0;
    }
    {
        let next_0 = ((((((2.9) * (p[12]))) + (((4.1) * (p[13]))))) + (((1.3) * (p[14]))));
        y[16] = next_0;
    }
    {
        let next_0 = exp((-(((0.19) * (p[8])))));
        y[7] = next_0;
    }
    {
        let next_0 = exp((-(((0.09) * (p[8])))));
        y[8] = next_0;
    }
    {
        let next_0 = exp((-(((0.057) * (p[8])))));
        y[9] = next_0;
    }
    {
        let next_0 = ((0.002) * (p[10]));
        y[10] = next_0;
    }
    {
        let next_0 = ((0.112) * (p[10]));
        y[11] = next_0;
    }
    {
        let next_0 = ((0.162) * (p[10]));
        y[12] = next_0;
    }
    {
        let next_0 = ((((y[17]) * (y[17]))) * (((3.0) - (((2.0) * (y[17]))))));
        y[18] = next_0;
    }
    {
        let next_0 = ((0.66) + (((((0.34) * (((y[1]) * (y[1]))))) * (((3.0) - (((2.0) * (y[1]))))))));
        y[2] = next_0;
    }
    {
        let next_0 = ((((((((((1.5) * (rumoca_real_min(1.0, ((4.0) * (p[9])))))) * (exp((((-(((0.18) * (p[9]))))) - (((0.1) * (p[8])))))))) * (p[10]))) * (rumoca_real_max(0.0, p[4])))) * (((rumoca_real_max(0.0, ((1.0) - (((abs(((((cos(y[14])) + (((0.65) * (cos(y[15])))))) + (((0.4) * (cos(y[16]))))))) * (2.6)))))) * (((rumoca_real_max(0.0, ((1.0) - (((abs(((((cos(y[14])) + (((0.65) * (cos(y[15])))))) + (((0.4) * (cos(y[16]))))))) * (2.6)))))) * (rumoca_real_max(0.0, ((1.0) - (((abs(((((cos(y[14])) + (((0.65) * (cos(y[15])))))) + (((0.4) * (cos(y[16]))))))) * (2.6)))))))))));
        y[13] = next_0;
    }
    {
        let next_0 = ((1.0) + (((y[18]) * (rumoca_real_min(0.24, rumoca_real_max(-0.5, ((((p[16]) - (0.87))) * (1.85))))))));
        y[19] = next_0;
    }
    {
        let next_0 = ((((((0.095) * (y[18]))) * (rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[16]) - (0.57))) / (0.34))))))) * (rumoca_real_max(0.0, (-(p[4])))));
        y[20] = next_0;
    }
    {
        let next_0 = ((((((((1.0) - (p[6]))) * (y[19]))) * (((((((1.0) - (p[20]))) * (p[0]))) + (((p[20]) * (p[17]))))))) + (((((p[6]) * (y[2]))) * (((((1.296) * (p[0]))) + (0.18480000000000002))))));
        y[3] = next_0;
    }
    {
        let next_0 = ((((((((1.0) - (p[6]))) * (y[19]))) * (((((((1.0) - (p[20]))) * (p[1]))) + (((p[20]) * (p[18]))))))) + (((((p[6]) * (y[2]))) * (((((1.188) * (p[1]))) + (0.14840000000000003))))));
        y[4] = next_0;
    }
    {
        let next_0 = ((((((((1.0) - (p[6]))) * (y[19]))) * (((((((1.0) - (p[20]))) * (p[2]))) + (((p[20]) * (p[19]))))))) + (((((p[6]) * (y[2]))) * (((((1.044) * (p[2]))) + (0.09520000000000002))))));
        y[5] = next_0;
    }
    {
        let next_0 = ((((((((0.48) + (((0.18) * (p[3]))))) + (((0.64) * (rumoca_real_max(0.0, p[4])))))) + (p[5]))) + (y[20]));
        y[0] = next_0;
    }
    {
        let next_0 = ((((((y[0]) * (exp((-(((0.085) * (p[9])))))))) + (p[11]))) + (y[13]));
        y[6] = next_0;
    }
    {
        let next_0 = rumoca_real_pow(rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((y[3]) * (y[6]))) * (y[7]))) + (((y[10]) * (((1.0) - (y[7])))))))), 0.45454545454545453);
        y[21] = next_0;
    }
    {
        let next_0 = rumoca_real_pow(rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((y[4]) * (y[6]))) * (y[8]))) + (((y[11]) * (((1.0) - (y[8])))))))), 0.45454545454545453);
        y[22] = next_0;
    }
    {
        let next_0 = rumoca_real_pow(rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((y[5]) * (y[6]))) * (y[9]))) + (((y[12]) * (((1.0) - (y[9])))))))), 0.45454545454545453);
        y[23] = next_0;
    }
    return y;
}
