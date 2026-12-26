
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
const rumoca_y_count = 29;
const rumoca_p_ax = 6;
const rumoca_p_ay = 7;
const rumoca_p_az = 8;
const rumoca_p_bx = 9;
const rumoca_p_by = 10;
const rumoca_p_bz = 11;
const rumoca_p_cx = 12;
const rumoca_p_cy = 13;
const rumoca_p_cz = 14;
const rumoca_y_determinant = 15;
const rumoca_y_diffuse = 26;
const rumoca_y_distance = 25;
const rumoca_p_dx = 3;
const rumoca_p_dy = 4;
const rumoca_p_dz = 5;
const rumoca_y_ex = 0;
const rumoca_y_ey = 1;
const rumoca_y_ez = 2;
const rumoca_y_face = 24;
const rumoca_y_fx = 3;
const rumoca_y_fy = 4;
const rumoca_y_fz = 5;
const rumoca_y_gx = 9;
const rumoca_y_gy = 10;
const rumoca_y_gz = 11;
const rumoca_y_inverse = 16;
const rumoca_y_length = 23;
const rumoca_y_nx = 20;
const rumoca_y_ny = 21;
const rumoca_y_nz = 22;
const rumoca_p_ox = 0;
const rumoca_p_oy = 1;
const rumoca_p_oz = 2;
const rumoca_y_px = 6;
const rumoca_y_py = 7;
const rumoca_y_pz = 8;
const rumoca_y_qx = 12;
const rumoca_y_qy = 13;
const rumoca_y_qz = 14;
const rumoca_p_sunX = 15;
const rumoca_p_sunY = 16;
const rumoca_p_sunZ = 17;
const rumoca_y_t = 19;
const rumoca_y_u = 17;
const rumoca_y_v = 18;
const rumoca_y_weightB = 27;
const rumoca_y_weightC = 28;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = ((p[9]) - (p[6]));
        y[0] = next_0;
    }
    {
        let next_0 = ((p[10]) - (p[7]));
        y[1] = next_0;
    }
    {
        let next_0 = ((p[11]) - (p[8]));
        y[2] = next_0;
    }
    {
        let next_0 = ((p[12]) - (p[6]));
        y[3] = next_0;
    }
    {
        let next_0 = ((p[13]) - (p[7]));
        y[4] = next_0;
    }
    {
        let next_0 = ((p[14]) - (p[8]));
        y[5] = next_0;
    }
    {
        let next_0 = ((p[0]) - (p[6]));
        y[9] = next_0;
    }
    {
        let next_0 = ((p[1]) - (p[7]));
        y[10] = next_0;
    }
    {
        let next_0 = ((p[2]) - (p[8]));
        y[11] = next_0;
    }
    {
        let next_0 = ((((p[3]) * (y[4]))) - (((p[4]) * (y[3]))));
        y[8] = next_0;
    }
    {
        let next_0 = ((((y[0]) * (y[4]))) - (((y[1]) * (y[3]))));
        y[22] = next_0;
    }
    {
        let next_0 = ((((p[4]) * (y[5]))) - (((p[5]) * (y[4]))));
        y[6] = next_0;
    }
    {
        let next_0 = ((((p[5]) * (y[3]))) - (((p[3]) * (y[5]))));
        y[7] = next_0;
    }
    {
        let next_0 = ((((y[1]) * (y[5]))) - (((y[2]) * (y[4]))));
        y[20] = next_0;
    }
    {
        let next_0 = ((((y[2]) * (y[3]))) - (((y[0]) * (y[5]))));
        y[21] = next_0;
    }
    {
        let next_0 = ((((y[9]) * (y[1]))) - (((y[10]) * (y[0]))));
        y[14] = next_0;
    }
    {
        let next_0 = ((((y[10]) * (y[2]))) - (((y[11]) * (y[1]))));
        y[12] = next_0;
    }
    {
        let next_0 = ((((y[11]) * (y[0]))) - (((y[9]) * (y[2]))));
        y[13] = next_0;
    }
    {
        let next_0 = ((((((y[0]) * (y[6]))) + (((y[1]) * (y[7]))))) + (((y[2]) * (y[8]))));
        y[15] = next_0;
    }
    {
        let next_0 = sqrt(((((((y[20]) * (y[20]))) + (((y[21]) * (y[21]))))) + (((y[22]) * (y[22])))));
        y[23] = next_0;
    }
    {
        let next_0 = select((0.0), (((1.0) / (y[15]))), (select(0.0, 1.0, (abs(y[15])) > (1e-7))) != 0.0);
        y[16] = next_0;
    }
    {
        let next_0 = select((-1.0), (1.0), (select(0.0, 1.0, (y[15]) >= (0.0))) != 0.0);
        y[24] = next_0;
    }
    {
        let next_0 = ((y[16]) * (((((((y[9]) * (y[6]))) + (((y[10]) * (y[7]))))) + (((y[11]) * (y[8]))))));
        y[27] = next_0;
    }
    {
        let next_0 = ((y[16]) * (((((((p[3]) * (y[12]))) + (((p[4]) * (y[13]))))) + (((p[5]) * (y[14]))))));
        y[28] = next_0;
    }
    {
        let next_0 = ((y[16]) * (((((((y[3]) * (y[12]))) + (((y[4]) * (y[13]))))) + (((y[5]) * (y[14]))))));
        y[19] = next_0;
    }
    {
        let next_0 = rumoca_real_max(0.0, ((((y[24]) * (((((((p[15]) * (y[20]))) + (((p[16]) * (y[21]))))) + (((p[17]) * (y[22]))))))) / (rumoca_real_max(1e-7, y[23]))));
        y[26] = next_0;
    }
    {
        let next_0 = y[27];
        y[17] = next_0;
    }
    {
        let next_0 = y[28];
        y[18] = next_0;
    }
    {
        let next_0 = select((10000000000.0), (y[19]), (select((0.0), (select(0.0, 1.0, (((y[27]) + (y[28]))) <= (1.0))), (select((0.0), (select(0.0, 1.0, (y[28]) >= (0.0))), (select((0.0), (select(0.0, 1.0, (y[27]) >= (0.0))), (select(0.0, 1.0, (y[19]) > (0.0001))) != 0.0)) != 0.0)) != 0.0)) != 0.0);
        y[25] = next_0;
    }
    return y;
}
