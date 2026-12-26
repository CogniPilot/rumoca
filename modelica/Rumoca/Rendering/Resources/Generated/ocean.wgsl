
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


const rumoca_p_count = 18;
const rumoca_y_count = 44;
const rumoca_y_airColor = 19;
const rumoca_y_airDistance = 14;
const rumoca_y_daylight = 37;
const rumoca_y_detail = 25;
const rumoca_y_distance = 43;
const rumoca_y_downwelling = 38;
const rumoca_p_eye = 0;
const rumoca_p_eyeDepth = 14;
const rumoca_y_foam = 10;
const rumoca_y_fog = 11;
const rumoca_y_fresnel = 5;
const rumoca_y_glint = 8;
const rumoca_y_incidentCos = 31;
const rumoca_y_normalLength = 3;
const rumoca_y_oceanWeight = 12;
const rumoca_y_opticalNormalLength = 30;
const rumoca_y_phaseEast = 26;
const rumoca_y_phaseNorth = 27;
const rumoca_p_ray = 3;
const rumoca_y_reflectance = 34;
const rumoca_y_reflectedSun = 6;
const rumoca_y_reflectedUp = 7;
const rumoca_y_refractedCos = 33;
const rumoca_y_refractedCos2 = 32;
const rumoca_y_rgb = 40;
const rumoca_y_shallows = 9;
const rumoca_y_skyCloud = 36;
const rumoca_y_skyZenith = 35;
const rumoca_y_slopeEast = 28;
const rumoca_y_slopeNorth = 29;
const rumoca_p_sun = 6;
const rumoca_y_sunDisk = 2;
const rumoca_p_surfacePoint = 15;
const rumoca_p_tide = 9;
const rumoca_y_transmission = 17;
const rumoca_y_viewSun = 0;
const rumoca_p_water = 10;
const rumoca_y_waterColor = 22;
const rumoca_y_waterCosine = 4;
const rumoca_y_waterDistance = 15;
const rumoca_y_waterLight = 18;
const rumoca_y_waterSide = 13;
const rumoca_y_waterVisibility = 39;
const rumoca_p_waveTime = 17;
const rumoca_y_windowIntensity = 16;
const rumoca_y_zenith = 1;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((p[3]) * (p[6]))) + (((p[4]) * (p[7]))))) + (((p[5]) * (p[8]))))));
        y[0] = next_0;
    }
    {
        let next_0 = rumoca_real_pow(rumoca_real_max(0.0, p[5]), 0.45);
        y[1] = next_0;
    }
    {
        let next_0 = sqrt(((((1.0) + (((p[11]) * (p[11]))))) + (((p[12]) * (p[12])))));
        y[3] = next_0;
    }
    {
        let next_0 = select((0.0), (1.0), (select(0.0, 1.0, (p[14]) > (0.0))) != 0.0);
        y[13] = next_0;
    }
    {
        let next_0 = select((0.0), (1.0), (select(0.0, 1.0, (p[5]) < (0.0))) != 0.0);
        y[12] = next_0;
    }
    {
        let next_0 = select((0.0), (rumoca_real_min(5000.0, rumoca_real_max(0.01, ((((((p[9]) + (p[10]))) - (p[2]))) / (rumoca_real_max(0.0001, p[5])))))), (select(0.0, 1.0, (p[5]) > (0.0))) != 0.0);
        y[15] = next_0;
    }
    {
        let next_0 = ((((((6.6) * (p[15]))) + (((3.1) * (p[16]))))) - (((5.8) * (p[17]))));
        y[26] = next_0;
    }
    {
        let next_0 = ((((((4.2) * (p[15]))) - (((7.4) * (p[16]))))) - (((6.4) * (p[17]))));
        y[27] = next_0;
    }
    {
        let next_0 = ((0.15) + (((0.85) * (rumoca_real_min(1.0, rumoca_real_max(0.0, ((((p[8]) + (0.1))) / (0.18))))))));
        y[37] = next_0;
    }
    {
        let next_0 = exp((-(((rumoca_real_max(0.0, p[13])) / (1.3)))));
        y[9] = next_0;
    }
    {
        let next_0 = ((0.48) * (rumoca_real_max(0.0, ((1.0) - (((abs(((p[13]) - (0.07)))) / (0.17)))))));
        y[10] = next_0;
    }
    {
        let next_0 = ((((0.12) * (exp(((16.0) * (log(rumoca_real_max(1e-20, y[0])))))))) + (((0.8) * (exp(((1024.0) * (log(rumoca_real_max(1e-20, y[0])))))))));
        y[2] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((((p[3]) * (p[11]))) + (((p[4]) * (p[12]))))) - (p[5]))) / (y[3]))));
        y[4] = next_0;
    }
    {
        let next_0 = ((y[12]) * (rumoca_real_min(5000.0, rumoca_real_max(0.01, ((((((p[2]) - (p[9]))) - (p[10]))) / (rumoca_real_max(0.0001, (-(p[5])))))))));
        y[14] = next_0;
    }
    {
        let next_0 = exp((-(((0.042) * (y[15])))));
        y[25] = next_0;
    }
    {
        let next_0 = ((exp((-(((0.055) * (y[15])))))) * (rumoca_real_min(1.0, rumoca_real_max(0.0, ((p[5]) / (0.14))))));
        y[39] = next_0;
    }
    {
        let next_0 = ((y[37]) * (exp((-(((0.045) * (p[14])))))));
        y[18] = next_0;
    }
    {
        let next_0 = ((0.02) + (((0.98) * (((((1.0) - (y[4]))) * (((((((1.0) - (y[4]))) * (((1.0) - (y[4]))))) * (((((1.0) - (y[4]))) * (((1.0) - (y[4]))))))))))));
        y[5] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((((((((p[3]) * (p[6]))) + (((p[4]) * (p[7]))))) + (((p[5]) * (p[8]))))) + (((((((2.0) * (y[4]))) * ((((((-(((p[11]) * (p[6]))))) - (((p[12]) * (p[7]))))) + (p[8]))))) / (y[3]))))));
        y[6] = next_0;
    }
    {
        let next_0 = rumoca_real_pow(rumoca_real_min(1.0, rumoca_real_max(0.0, ((p[5]) + (((((2.0) * (y[4]))) / (y[3])))))), 0.45);
        y[7] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (y[13]))) * (y[14]))) + (((y[13]) * (y[15]))));
        y[43] = next_0;
    }
    {
        let next_0 = ((1.0) - (exp((-(((y[14]) / (190.0)))))));
        y[11] = next_0;
    }
    {
        let next_0 = ((p[11]) + (((y[25]) * (((((0.066) * (cos(y[26])))) + (((0.028) * (cos(y[27])))))))));
        y[28] = next_0;
    }
    {
        let next_0 = ((p[12]) + (((y[25]) * (((((0.031) * (cos(y[26])))) - (((0.069) * (cos(y[27])))))))));
        y[29] = next_0;
    }
    {
        let next_0 = ((((0.13) * (((rumoca_real_max(0.0, p[5])) * (rumoca_real_max(0.0, p[5])))))) * (y[18]));
        y[38] = next_0;
    }
    {
        let next_0 = ((((0.23) * (exp(((48.0) * (log(rumoca_real_max(1e-20, y[6])))))))) + (((0.47) * (exp(((320.0) * (log(rumoca_real_max(1e-20, y[6])))))))));
        y[8] = next_0;
    }
    {
        let next_0 = sqrt(((((1.0) + (((y[28]) * (y[28]))))) + (((y[29]) * (y[29])))));
        y[30] = next_0;
    }
    {
        let next_0 = rumoca_real_max(0.0, ((cos(((((((7.0) * (p[3]))) + (((12.0) * (p[5]))))) + (((5.0) * (y[28])))))) * (cos(((((((9.0) * (p[4]))) - (((10.0) * (p[5]))))) + (((5.0) * (y[29]))))))));
        y[36] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, ((((((1.0) - (y[12]))) * (((((0.74) - (((0.51) * (y[1]))))) + (y[2]))))) + (((y[12]) * (((((y[11]) * (0.74))) + (((((1.0) - (y[11]))) * (((((((1.0) - (y[10]))) * (((((((((1.0) - (y[5]))) * (((0.05) + (((0.25) * (y[9]))))))) + (((y[5]) * (((0.74) - (((0.51) * (y[7]))))))))) + (y[8]))))) + (((y[10]) * (0.84)))))))))))));
        y[19] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, ((((((1.0) - (y[12]))) * (((((0.82) - (((0.36) * (y[1]))))) + (((0.84) * (y[2]))))))) + (((y[12]) * (((((y[11]) * (0.82))) + (((((1.0) - (y[11]))) * (((((((1.0) - (y[10]))) * (((((((((1.0) - (y[5]))) * (((0.29) + (((0.34) * (y[9]))))))) + (((y[5]) * (((0.82) - (((0.36) * (y[7]))))))))) + (((0.85) * (y[8]))))))) + (((y[10]) * (0.92)))))))))))));
        y[20] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, ((((((1.0) - (y[12]))) * (((((0.89) - (((0.17) * (y[1]))))) + (((0.62) * (y[2]))))))) + (((y[12]) * (((((y[11]) * (0.89))) + (((((1.0) - (y[11]))) * (((((((1.0) - (y[10]))) * (((((((((1.0) - (y[5]))) * (((0.37) + (((0.22) * (y[9]))))))) + (((y[5]) * (((0.89) - (((0.17) * (y[7]))))))))) + (((0.65) * (y[8]))))))) + (((y[10]) * (0.94)))))))))))));
        y[21] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, (((((((-(((p[3]) * (y[28]))))) - (((p[4]) * (y[29]))))) + (p[5]))) / (y[30]))));
        y[31] = next_0;
    }
    {
        let next_0 = ((1.0) - (((1.776889) * (((1.0) - (((y[31]) * (y[31]))))))));
        y[32] = next_0;
    }
    {
        let next_0 = sqrt(rumoca_real_max(0.0, y[32]));
        y[33] = next_0;
    }
    {
        let next_0 = rumoca_real_min(1.0, rumoca_real_max(0.0, ((y[32]) / (0.065))));
        y[16] = next_0;
    }
    {
        let next_0 = ((((((((((((1.333) * (y[31]))) - (y[33]))) / (rumoca_real_max(0.001, ((((1.333) * (y[31]))) + (y[33])))))) * (((((((1.333) * (y[31]))) - (y[33]))) / (rumoca_real_max(0.001, ((((1.333) * (y[31]))) + (y[33])))))))) / (2.0))) + (((((((((y[31]) - (((1.333) * (y[33]))))) / (rumoca_real_max(0.001, ((y[31]) + (((1.333) * (y[33])))))))) * (((((y[31]) - (((1.333) * (y[33]))))) / (rumoca_real_max(0.001, ((y[31]) + (((1.333) * (y[33])))))))))) / (2.0))));
        y[34] = next_0;
    }
    {
        let next_0 = rumoca_real_pow(rumoca_real_min(1.0, rumoca_real_max(0.0, ((((1.333) * (p[5]))) + (((((y[33]) - (((1.333) * (y[31]))))) / (y[30])))))), 0.45);
        y[35] = next_0;
    }
    {
        let next_0 = ((y[16]) * (((1.0) - (y[34]))));
        y[17] = next_0;
    }
    {
        let next_0 = ((((((y[18]) * (((0.046) + (((((0.03) * (y[31]))) * (y[39]))))))) + (((y[38]) * (0.22))))) + (((((y[39]) * (y[17]))) * (((((0.45) - (((0.24) * (y[35]))))) + (((0.29) * (y[36]))))))));
        y[22] = next_0;
    }
    {
        let next_0 = ((((((y[18]) * (((0.37) + (((((0.08) * (y[31]))) * (y[39]))))))) + (((y[38]) * (0.7))))) + (((((y[39]) * (y[17]))) * (((((0.33) - (((0.09) * (y[35]))))) + (((0.26) * (y[36]))))))));
        y[23] = next_0;
    }
    {
        let next_0 = ((((((y[18]) * (((0.44) + (((((0.1) * (y[31]))) * (y[39]))))))) + (y[38]))) + (((((y[39]) * (y[17]))) * (((((0.27) - (((0.06) * (y[35]))))) + (((0.24) * (y[36]))))))));
        y[24] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (y[13]))) * (y[19]))) + (((y[13]) * (y[22]))));
        y[40] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (y[13]))) * (y[20]))) + (((y[13]) * (y[23]))));
        y[41] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (y[13]))) * (y[21]))) + (((y[13]) * (y[24]))));
        y[42] = next_0;
    }
    return y;
}
