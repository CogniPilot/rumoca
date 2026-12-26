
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


const rumoca_p_count = 43;
const rumoca_y_count = 105;
const rumoca_y_across = 75;
const rumoca_y_along = 74;
const rumoca_p_aspect = 42;
const rumoca_p_assetScale = 37;
const rumoca_p_azimuth = 39;
const rumoca_y_bearing = 70;
const rumoca_y_clipW = 79;
const rumoca_y_clipX = 76;
const rumoca_y_clipY = 77;
const rumoca_y_clipZ = 78;
const rumoca_y_east = 71;
const rumoca_p_elevation = 40;
const rumoca_p_far = 2;
const rumoca_p_followI = 34;
const rumoca_p_followJ = 35;
const rumoca_p_followK = 36;
const rumoca_p_followW = 33;
const rumoca_p_followX = 30;
const rumoca_p_followY = 31;
const rumoca_p_followZ = 32;
const rumoca_y_forward_a = 102;
const rumoca_y_forward_b = 103;
const rumoca_y_forward_c = 104;
const rumoca_y_forward_dx = 67;
const rumoca_y_forward_dy = 68;
const rumoca_y_forward_dz = 69;
const rumoca_y_forward_i = 61;
const rumoca_y_forward_j = 62;
const rumoca_y_forward_k = 63;
const rumoca_y_forward_w = 60;
const rumoca_y_forward_x = 64;
const rumoca_y_forward_y = 65;
const rumoca_y_forward_z = 66;
const rumoca_y_light = 80;
const rumoca_p_modelI = 27;
const rumoca_p_modelJ = 28;
const rumoca_p_modelK = 29;
const rumoca_p_modelW = 26;
const rumoca_p_modelX = 23;
const rumoca_p_modelY = 24;
const rumoca_p_modelZ = 25;
const rumoca_y_n0_a = 90;
const rumoca_y_n0_b = 91;
const rumoca_y_n0_c = 92;
const rumoca_y_n0_dx = 27;
const rumoca_y_n0_dy = 28;
const rumoca_y_n0_dz = 29;
const rumoca_y_n0_i = 21;
const rumoca_y_n0_j = 22;
const rumoca_y_n0_k = 23;
const rumoca_y_n0_w = 20;
const rumoca_y_n0_x = 24;
const rumoca_y_n0_y = 25;
const rumoca_y_n0_z = 26;
const rumoca_y_n1_a = 93;
const rumoca_y_n1_b = 94;
const rumoca_y_n1_c = 95;
const rumoca_y_n1_dx = 37;
const rumoca_y_n1_dy = 38;
const rumoca_y_n1_dz = 39;
const rumoca_y_n1_i = 31;
const rumoca_y_n1_j = 32;
const rumoca_y_n1_k = 33;
const rumoca_y_n1_w = 30;
const rumoca_y_n1_x = 34;
const rumoca_y_n1_y = 35;
const rumoca_y_n1_z = 36;
const rumoca_y_n2_a = 99;
const rumoca_y_n2_b = 100;
const rumoca_y_n2_c = 101;
const rumoca_y_n2_dx = 57;
const rumoca_y_n2_dy = 58;
const rumoca_y_n2_dz = 59;
const rumoca_y_n2_i = 51;
const rumoca_y_n2_j = 52;
const rumoca_y_n2_k = 53;
const rumoca_y_n2_w = 50;
const rumoca_y_n2_x = 54;
const rumoca_y_n2_y = 55;
const rumoca_y_n2_z = 56;
const rumoca_p_near = 1;
const rumoca_p_nodeI = 13;
const rumoca_p_nodeJ = 14;
const rumoca_p_nodeK = 15;
const rumoca_p_nodeW = 12;
const rumoca_p_nodeX = 9;
const rumoca_p_nodeY = 10;
const rumoca_p_nodeZ = 11;
const rumoca_p_normalX = 6;
const rumoca_p_normalY = 7;
const rumoca_p_normalZ = 8;
const rumoca_y_north = 72;
const rumoca_y_p0_a = 84;
const rumoca_y_p0_b = 85;
const rumoca_y_p0_c = 86;
const rumoca_y_p0_dx = 7;
const rumoca_y_p0_dy = 8;
const rumoca_y_p0_dz = 9;
const rumoca_y_p0_i = 1;
const rumoca_y_p0_j = 2;
const rumoca_y_p0_k = 3;
const rumoca_y_p0_w = 0;
const rumoca_y_p0_x = 4;
const rumoca_y_p0_y = 5;
const rumoca_y_p0_z = 6;
const rumoca_y_p1_a = 87;
const rumoca_y_p1_b = 88;
const rumoca_y_p1_c = 89;
const rumoca_y_p1_dx = 17;
const rumoca_y_p1_dy = 18;
const rumoca_y_p1_dz = 19;
const rumoca_y_p1_i = 11;
const rumoca_y_p1_j = 12;
const rumoca_y_p1_k = 13;
const rumoca_y_p1_w = 10;
const rumoca_y_p1_x = 14;
const rumoca_y_p1_y = 15;
const rumoca_y_p1_z = 16;
const rumoca_y_p2_a = 96;
const rumoca_y_p2_b = 97;
const rumoca_y_p2_c = 98;
const rumoca_y_p2_dx = 47;
const rumoca_y_p2_dy = 48;
const rumoca_y_p2_dz = 49;
const rumoca_y_p2_i = 41;
const rumoca_y_p2_j = 42;
const rumoca_y_p2_k = 43;
const rumoca_y_p2_w = 40;
const rumoca_y_p2_x = 44;
const rumoca_y_p2_y = 45;
const rumoca_y_p2_z = 46;
const rumoca_p_parentI = 20;
const rumoca_p_parentJ = 21;
const rumoca_p_parentK = 22;
const rumoca_p_parentW = 19;
const rumoca_p_parentX = 16;
const rumoca_p_parentY = 17;
const rumoca_p_parentZ = 18;
const rumoca_p_range = 41;
const rumoca_p_tanHalfFov = 0;
const rumoca_y_up = 73;
const rumoca_p_useGltf = 38;
const rumoca_p_vertexX = 3;
const rumoca_p_vertexY = 4;
const rumoca_p_vertexZ = 5;
const rumoca_y_worldX = 81;
const rumoca_y_worldY = 82;
const rumoca_y_worldZ = 83;
fn rumoca_evaluate(p: array<f32, rumoca_p_count>, time: f32) -> array<f32, rumoca_y_count> {
    var y: array<f32, rumoca_y_count>;
    {
        let next_0 = p[12];
        y[0] = next_0;
    }
    {
        let next_0 = p[13];
        y[1] = next_0;
    }
    {
        let next_0 = p[14];
        y[2] = next_0;
    }
    {
        let next_0 = p[15];
        y[3] = next_0;
    }
    {
        let next_0 = p[3];
        y[4] = next_0;
    }
    {
        let next_0 = p[4];
        y[5] = next_0;
    }
    {
        let next_0 = p[5];
        y[6] = next_0;
    }
    {
        let next_0 = p[19];
        y[10] = next_0;
    }
    {
        let next_0 = p[20];
        y[11] = next_0;
    }
    {
        let next_0 = p[21];
        y[12] = next_0;
    }
    {
        let next_0 = p[22];
        y[13] = next_0;
    }
    {
        let next_0 = p[12];
        y[20] = next_0;
    }
    {
        let next_0 = p[13];
        y[21] = next_0;
    }
    {
        let next_0 = p[14];
        y[22] = next_0;
    }
    {
        let next_0 = p[15];
        y[23] = next_0;
    }
    {
        let next_0 = p[6];
        y[24] = next_0;
    }
    {
        let next_0 = p[7];
        y[25] = next_0;
    }
    {
        let next_0 = p[8];
        y[26] = next_0;
    }
    {
        let next_0 = p[19];
        y[30] = next_0;
    }
    {
        let next_0 = p[20];
        y[31] = next_0;
    }
    {
        let next_0 = p[21];
        y[32] = next_0;
    }
    {
        let next_0 = p[22];
        y[33] = next_0;
    }
    {
        let next_0 = p[26];
        y[40] = next_0;
    }
    {
        let next_0 = p[27];
        y[41] = next_0;
    }
    {
        let next_0 = p[28];
        y[42] = next_0;
    }
    {
        let next_0 = p[29];
        y[43] = next_0;
    }
    {
        let next_0 = p[26];
        y[50] = next_0;
    }
    {
        let next_0 = p[27];
        y[51] = next_0;
    }
    {
        let next_0 = p[28];
        y[52] = next_0;
    }
    {
        let next_0 = p[29];
        y[53] = next_0;
    }
    {
        let next_0 = p[33];
        y[60] = next_0;
    }
    {
        let next_0 = p[34];
        y[61] = next_0;
    }
    {
        let next_0 = p[35];
        y[62] = next_0;
    }
    {
        let next_0 = p[36];
        y[63] = next_0;
    }
    {
        let next_0 = 1.0;
        y[64] = next_0;
    }
    {
        let next_0 = 0.0;
        y[65] = next_0;
    }
    {
        let next_0 = 0.0;
        y[66] = next_0;
    }
    {
        let next_0 = 0.0;
        y[67] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[1]) * (y[5]))) - (((y[2]) * (y[4]))))));
        y[9] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[2]) * (y[6]))) - (((y[3]) * (y[5]))))));
        y[7] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[3]) * (y[4]))) - (((y[1]) * (y[6]))))));
        y[8] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[21]) * (y[25]))) - (((y[22]) * (y[24]))))));
        y[29] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[22]) * (y[26]))) - (((y[23]) * (y[25]))))));
        y[27] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[23]) * (y[24]))) - (((y[21]) * (y[26]))))));
        y[28] = next_0;
    }
    {
        let next_0 = ((2.0) * (((0.0) - (y[62]))));
        y[69] = next_0;
    }
    {
        let next_0 = ((2.0) * (y[63]));
        y[68] = next_0;
    }
    {
        let next_0 = ((((((y[4]) + (((y[0]) * (y[7]))))) + (((y[2]) * (y[9]))))) - (((y[3]) * (y[8]))));
        y[84] = next_0;
    }
    {
        let next_0 = ((((((y[5]) + (((y[0]) * (y[8]))))) + (((y[3]) * (y[7]))))) - (((y[1]) * (y[9]))));
        y[85] = next_0;
    }
    {
        let next_0 = ((((((y[6]) + (((y[0]) * (y[9]))))) + (((y[1]) * (y[8]))))) - (((y[2]) * (y[7]))));
        y[86] = next_0;
    }
    {
        let next_0 = ((((((y[24]) + (((y[20]) * (y[27]))))) + (((y[22]) * (y[29]))))) - (((y[23]) * (y[28]))));
        y[90] = next_0;
    }
    {
        let next_0 = ((((((y[25]) + (((y[20]) * (y[28]))))) + (((y[23]) * (y[27]))))) - (((y[21]) * (y[29]))));
        y[91] = next_0;
    }
    {
        let next_0 = ((((((y[26]) + (((y[20]) * (y[29]))))) + (((y[21]) * (y[28]))))) - (((y[22]) * (y[27]))));
        y[92] = next_0;
    }
    {
        let next_0 = ((((1.0) + (((y[62]) * (y[69]))))) - (((y[63]) * (y[68]))));
        y[102] = next_0;
    }
    {
        let next_0 = ((((((0.0) + (((y[60]) * (y[68]))))) + (0.0))) - (((y[61]) * (y[69]))));
        y[103] = next_0;
    }
    {
        let next_0 = ((((0.0) + (((y[60]) * (y[69]))))) + (((y[61]) * (y[68]))));
        y[104] = next_0;
    }
    {
        let next_0 = ((y[84]) + (p[9]));
        y[14] = next_0;
    }
    {
        let next_0 = ((y[85]) + (p[10]));
        y[15] = next_0;
    }
    {
        let next_0 = ((y[86]) + (p[11]));
        y[16] = next_0;
    }
    {
        let next_0 = y[90];
        y[34] = next_0;
    }
    {
        let next_0 = y[91];
        y[35] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[31]) * (y[91]))) - (((y[32]) * (y[90]))))));
        y[39] = next_0;
    }
    {
        let next_0 = y[92];
        y[36] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[32]) * (y[92]))) - (((y[33]) * (y[91]))))));
        y[37] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[33]) * (y[90]))) - (((y[31]) * (y[92]))))));
        y[38] = next_0;
    }
    {
        let next_0 = ((p[39]) + (atan2(y[103], y[102])));
        y[70] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[11]) * (y[15]))) - (((y[12]) * (y[14]))))));
        y[19] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[12]) * (y[16]))) - (((y[13]) * (y[15]))))));
        y[17] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[13]) * (y[14]))) - (((y[11]) * (y[16]))))));
        y[18] = next_0;
    }
    {
        let next_0 = ((((((y[90]) + (((y[30]) * (y[37]))))) + (((y[32]) * (y[39]))))) - (((y[33]) * (y[38]))));
        y[93] = next_0;
    }
    {
        let next_0 = ((((((y[91]) + (((y[30]) * (y[38]))))) + (((y[33]) * (y[37]))))) - (((y[31]) * (y[39]))));
        y[94] = next_0;
    }
    {
        let next_0 = ((((((y[92]) + (((y[30]) * (y[39]))))) + (((y[31]) * (y[38]))))) - (((y[32]) * (y[37]))));
        y[95] = next_0;
    }
    {
        let next_0 = ((((((y[14]) + (((y[10]) * (y[17]))))) + (((y[12]) * (y[19]))))) - (((y[13]) * (y[18]))));
        y[87] = next_0;
    }
    {
        let next_0 = ((((((y[15]) + (((y[10]) * (y[18]))))) + (((y[13]) * (y[17]))))) - (((y[11]) * (y[19]))));
        y[88] = next_0;
    }
    {
        let next_0 = ((((((y[16]) + (((y[10]) * (y[19]))))) + (((y[11]) * (y[18]))))) - (((y[12]) * (y[17]))));
        y[89] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (p[38]))) * (y[94]))) - (((p[38]) * (y[93]))));
        y[55] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (p[38]))) * (y[93]))) - (((p[38]) * (y[95]))));
        y[54] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (p[38]))) * (y[95]))) + (((p[38]) * (y[94]))));
        y[56] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (p[38]))) * (((y[88]) + (p[17]))))) - (((p[38]) * (((y[87]) + (p[16]))))));
        y[45] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (p[38]))) * (((y[87]) + (p[16]))))) - (((p[38]) * (((y[89]) + (p[18]))))));
        y[44] = next_0;
    }
    {
        let next_0 = ((((((1.0) - (p[38]))) * (((y[89]) + (p[18]))))) + (((p[38]) * (((y[88]) + (p[17]))))));
        y[46] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[51]) * (y[55]))) - (((y[52]) * (y[54]))))));
        y[59] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[52]) * (y[56]))) - (((y[53]) * (y[55]))))));
        y[57] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[53]) * (y[54]))) - (((y[51]) * (y[56]))))));
        y[58] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[41]) * (y[45]))) - (((y[42]) * (y[44]))))));
        y[49] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[42]) * (y[46]))) - (((y[43]) * (y[45]))))));
        y[47] = next_0;
    }
    {
        let next_0 = ((2.0) * (((((y[43]) * (y[44]))) - (((y[41]) * (y[46]))))));
        y[48] = next_0;
    }
    {
        let next_0 = ((((((y[54]) + (((y[50]) * (y[57]))))) + (((y[52]) * (y[59]))))) - (((y[53]) * (y[58]))));
        y[99] = next_0;
    }
    {
        let next_0 = ((((((y[55]) + (((y[50]) * (y[58]))))) + (((y[53]) * (y[57]))))) - (((y[51]) * (y[59]))));
        y[100] = next_0;
    }
    {
        let next_0 = ((((((y[56]) + (((y[50]) * (y[59]))))) + (((y[51]) * (y[58]))))) - (((y[52]) * (y[57]))));
        y[101] = next_0;
    }
    {
        let next_0 = ((((((y[44]) + (((y[40]) * (y[47]))))) + (((y[42]) * (y[49]))))) - (((y[43]) * (y[48]))));
        y[96] = next_0;
    }
    {
        let next_0 = ((((((y[45]) + (((y[40]) * (y[48]))))) + (((y[43]) * (y[47]))))) - (((y[41]) * (y[49]))));
        y[97] = next_0;
    }
    {
        let next_0 = ((((((y[46]) + (((y[40]) * (y[49]))))) + (((y[41]) * (y[48]))))) - (((y[42]) * (y[47]))));
        y[98] = next_0;
    }
    {
        let next_0 = ((0.5) + (((0.5) * (rumoca_real_max(0.0, ((((((0.36) * (y[99]))) - (((0.48) * (y[100]))))) + (((0.8) * (y[101])))))))));
        y[80] = next_0;
    }
    {
        let next_0 = ((p[23]) + (((p[37]) * (y[96]))));
        y[81] = next_0;
    }
    {
        let next_0 = ((p[24]) + (((p[37]) * (y[97]))));
        y[82] = next_0;
    }
    {
        let next_0 = ((p[25]) + (((p[37]) * (y[98]))));
        y[83] = next_0;
    }
    {
        let next_0 = ((y[81]) - (p[30]));
        y[71] = next_0;
    }
    {
        let next_0 = ((y[82]) - (p[31]));
        y[72] = next_0;
    }
    {
        let next_0 = ((((y[83]) - (p[32]))) - (1.15));
        y[73] = next_0;
    }
    {
        let next_0 = ((((cos(y[70])) * (y[71]))) + (((sin(y[70])) * (y[72]))));
        y[74] = next_0;
    }
    {
        let next_0 = ((((cos(y[70])) * (y[72]))) - (((sin(y[70])) * (y[71]))));
        y[75] = next_0;
    }
    {
        let next_0 = ((((((cos(p[40])) * (y[73]))) - (((sin(p[40])) * (y[74]))))) / (0.5205670505517462));
        y[77] = next_0;
    }
    {
        let next_0 = ((((p[41]) - (((cos(p[40])) * (y[74]))))) - (((sin(p[40])) * (y[73]))));
        y[79] = next_0;
    }
    {
        let next_0 = ((y[75]) / (((0.5205670505517462) * (p[42]))));
        y[76] = next_0;
    }
    {
        let next_0 = ((((500.0) * (((y[79]) - (0.1))))) / (499.9));
        y[78] = next_0;
    }
    return y;
}
