// SPDX-License-Identifier: MulanPSL-2.0
// Source MJCF SHA-256 0ee7c21aa48849fc4deefd405a1c311a3479715781670dc4d7c1ac12f7c51c6b
within RumPakStd.Entities.AgibotA3Ultra;
model P1System "Place the AGIBOT A3 Ultra P1.0 with the imported joint coordinates and coupled contact"
  package P1 "P1.0 link parameters in MJCF body order"
    import Quat = Rumoca.LieGroups.SO3.Quat;

    constant Integer parent[64]={0,1,2,3,4,5,
      4,7,8,9,10,11,12,13,14,15,16,17,13,19,20,13,22,13,24,25,13,27,28,
      4,30,31,32,33,34,35,36,37,38,39,40,36,42,43,36,45,36,47,48,36,50,51,
      1,53,54,55,56,57,1,59,60,61,62,63};

    // Kilograms, centre of mass in metres, principal-to-link quaternion (w,x,y,z),
    // then the three principal moments in kg.m2.
    constant Real links[64,11]=[
      4.88725,-0.000916094,0.00093115,-0.126755,0.996851,-0.0792601,-0.00250031,0.00069912,0.0232719,0.0180057,0.0144003; // pelvis_link
      0.258774,0.0018168,-0.00204337,-0.0228619,0.056891,0.725998,-0.0393199,0.68421,0.000360867,0.000232085,0.000183698; // waist_yaw_Link
      0.188669,-0.02,0,0.0024982,0,0.707107,0,0.707107,4.8e-05,2.953e-05,2.952e-05; // waist_roll_Link
      18.114,0.0186543,-0.000463014,0.198752,0.999556,-0.00254895,-0.0222856,-0.0196149,0.234053,0.191803,0.13511; // torso_Link
      0.8,0.0103529,4.71e-06,0.142272,0.706926,0.0248349,0.0247423,0.706418,0.00128889,0.00123886,0.000887636; // head_yaw_Link
      1.672,0.0354018,3.601e-05,0.038582,0.278956,0.684026,0.591906,0.322397,0.00810342,0.00804117,0.00591885; // ultra_head_pitch_Link
      1.01945,0.00096906,0.0547743,0.00016529,0.721275,0.692333,0.0172613,0.0117828,0.00117978,0.000989191,0.000956331; // left_shoulder_pitch_Link
      0.890486,5.07e-06,0.00923692,-0.0865874,0.714645,0.0375872,-0.000318489,0.698476,0.00254936,0.00226679,0.00114044; // left_shoulder_roll_Link
      0.999559,0.00426502,-0.00144977,-0.0890828,0.713571,-0.043208,-0.0266623,0.698741,0.00331014,0.00326462,0.000848276; // left_shoulder_yaw_Link
      0.712044,0.0776011,-0.00121006,-0.0104096,-0.0210142,0.709386,0.0505757,0.702689,0.00124115,0.00117025,0.000537076; // left_elbow_Link
      0.19186,0.0209014,-0.00032839,1.007e-05,0.286321,0.645908,-0.288116,0.646384,0.00019562,0.000163226,0.000151184; // left_wrist_roll_Link
      0.567464,0.022825,-0.00080274,-0.0007711,0.486247,0.495615,0.521419,0.496037,0.000515892,0.000514735,0.000233443; // left_wrist_pitch_Link
      0.501873,0.0188796,0.0411112,0.0295571,0.940323,0.104738,-0.31725,0.0646115,0.00240617,0.00205409,0.000938616; // left_wrist_yaw_Link
      0.0179,0.018588,0.0062386,0.0002106,0.998964,-0.0338048,-0.0185812,0.0241531,3.64497e-06,2.68176e-06,1.75327e-06; // L_thumb_roll_link
      0.0061,0,-0.0120925,-0.0060829,0.9992,0.0391086,0.00819819,-0.00139656,1.21016e-06,9.82351e-07,5.97484e-07; // L_thumb_abad_link
      0.045,-1.45e-05,-0.019045,0.0020161,0.740935,0.671556,-0.00358202,0.00383776,1.14901e-05,1.05421e-05,5.10781e-06; // L_thumb_mcp_link
      0.0284,0.0004121,-0.0066398,-0.0025675,0.810817,0.573138,-0.094026,0.0724441,4.56031e-06,4.17862e-06,2.29107e-06; // L_thumb_pip_link
      0.011,-0.0001343,-0.0104003,-0.0042117,0.605504,0.365192,-0.365192,0.605504,1.11022e-06,1.1e-06,6.49783e-07; // L_thumb_dip_link
      0.0349,-0.0009337,-2.37e-05,0.0063625,0.70661,0.0264921,0.0264921,0.70661,7.81e-06,6.76478e-06,2.34522e-06; // L_index_abad_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // L_index_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // L_index_dip_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // L_middle_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // L_middle_dip_link
      0.0349,-0.0009337,-2.37e-05,0.0063625,0.70661,0.0264921,0.0264921,0.70661,7.81e-06,6.76478e-06,2.34522e-06; // L_ring_abad_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // L_ring_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // L_ring_dip_link
      0.0349,-0.0009337,-2.37e-05,0.0063625,0.70661,0.0264921,0.0264921,0.70661,7.81e-06,6.76478e-06,2.34522e-06; // L_pinky_abad_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // L_pinky_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // L_pinky_dip_link
      1.01942,0.00097159,-0.0547742,0.00018343,0.702891,0.710995,-0.0122886,-0.0167424,0.00117971,0.000989006,0.00095622; // right_shoulder_pitch_Link
      0.890169,0.00014979,-0.00929496,-0.0864344,0.702001,-0.000812467,0.0367826,0.711225,0.0025451,0.00226208,0.00114163; // right_shoulder_roll_Link
      0.998599,0.00413428,0.00146128,-0.0895327,0.715978,-0.0247346,-0.043496,0.696328,0.00332583,0.00327983,0.000848304; // right_shoulder_yaw_Link
      0.711878,0.0776546,0.00122539,-0.0103208,0.0156278,0.711467,-0.0557273,0.700332,0.00123618,0.00116622,0.000538053; // right_elbow_Link
      0.19186,0.0209014,0.00032839,-1.007e-05,0.646384,0.288116,-0.645908,0.286321,0.00019562,0.000163226,0.000151184; // right_wrist_roll_Link
      0.567464,0.022825,0.00080274,0.0007711,0.521419,0.496037,0.486247,0.495615,0.000515892,0.000514735,0.000233443; // right_wrist_pitch_Link
      0.500805,0.0115939,0.0197685,0.0321886,0.901132,0.305632,-0.287038,0.110271,0.00243398,0.00205027,0.000856239; // right_wrist_yaw_Link
      0.0179,0.018588,-0.0062386,0.0002106,0.998964,0.0338048,-0.0185812,-0.0241531,3.64497e-06,2.68176e-06,1.75327e-06; // R_thumb_roll_link
      0.0061,0,0.0120925,-0.0060829,0.9992,-0.0391086,0.00819819,0.00139656,1.21016e-06,9.82351e-07,5.97484e-07; // R_thumb_abad_link
      0.045,-1.45e-05,0.019045,0.0020161,0.671556,0.740935,-0.00383776,0.00358202,1.14901e-05,1.05421e-05,5.10781e-06; // R_thumb_mcp_link
      0.0284,0.0004121,0.0066398,-0.0025675,0.573138,0.810817,-0.0724441,0.094026,4.56031e-06,4.17862e-06,2.29107e-06; // R_thumb_pip_link
      0.011,-0.0001343,0.0104003,-0.0042117,0.365192,0.605504,-0.605504,0.365192,1.11022e-06,1.1e-06,6.49783e-07; // R_thumb_dip_link
      0.0349,-0.0009337,-2.37e-05,0.0063625,0.70661,0.0264921,0.0264921,0.70661,7.81e-06,6.76478e-06,2.34522e-06; // R_index_abad_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // R_index_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // R_index_dip_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // R_middle_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // R_middle_dip_link
      0.0349,-0.0009337,-2.37e-05,0.0063625,0.70661,0.0264921,0.0264921,0.70661,7.81e-06,6.76478e-06,2.34522e-06; // R_ring_abad_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // R_ring_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // R_ring_dip_link
      0.0349,-0.0009337,-2.37e-05,0.0063625,0.70661,0.0264921,0.0264921,0.70661,7.81e-06,6.76478e-06,2.34522e-06; // R_pinky_abad_link
      0.0125,-0.0009312,-9.8e-06,0.0120489,0.705497,0.0476806,0.0476806,0.705497,3.23e-06,3.20753e-06,5.82474e-07; // R_pinky_pip_link
      0.0047,0.0002904,4.82e-05,0.0167403,0.707009,-0.0117672,-0.0117672,0.707009,7.7e-07,7.60666e-07,1.59334e-07; // R_pinky_dip_link
      1.9371,0.00711378,0.00508134,-0.0361325,0.958114,0.283277,-0.0308669,-0.0286157,0.00376868,0.0031968,0.00214498; // left_hip_pitch_Link
      0.838376,-0.0039087,-0.0002776,-0.0319937,0.567429,0.431544,0.536808,0.451255,0.00284501,0.00253158,0.00206136; // left_hip_roll_Link
      2.8504,0.00550427,-0.00070281,-0.180837,0.994471,-0.00535069,-0.0343171,-0.0990971,0.0312178,0.0310727,0.00617431; // left_hip_yaw_Link
      5.37309,0.00232523,-0.00081952,-0.116431,0.676107,0.0137832,0.00787902,0.736632,0.0954338,0.0936997,0.00830203; // left_knee_Link
      0.127758,0.00253567,-0.00150001,0.00014135,0,0.707737,0,0.706476,4.43101e-05,3.55e-05,1.62799e-05; // left_ankle_pitch_Link
      0.747056,0.0282846,-0.00151669,-0.0492679,0.000159591,0.736212,0.000495015,0.676751,0.00381308,0.00367379,0.000695432; // left_ankle_roll_Link
      1.93953,0.00718637,-0.00469441,-0.0359151,0.956256,-0.289621,-0.0303502,0.027791,0.00379225,0.00322616,0.00214257; // right_hip_pitch_Link
      0.851372,-0.00244781,0.0002798,-0.0321423,0.457613,0.529761,0.429579,0.570443,0.00288614,0.00256044,0.00208691; // right_hip_roll_Link
      2.84868,0.00666995,0.00071337,-0.180718,0.99686,0.00661354,-0.0351814,0.0706323,0.0311244,0.0309768,0.00615991; // right_hip_yaw_Link
      5.37091,0.00367243,0.00090455,-0.11646,0.733163,0.0083697,0.0140024,0.679857,0.0958155,0.0940964,0.00828124; // right_knee_Link
      0.127758,0.00366571,0.00149999,0.00014153,0,0.707737,0,0.706476,4.43101e-05,3.55e-05,1.62799e-05; // right_ankle_pitch_Link
      0.747056,0.0294182,0.00148331,-0.0492658,0.00015983,0.736188,0.000495247,0.676777,0.00381308,0.00367379,0.00069543]; // right_ankle_roll_Link

    // Translation (m), joint frame quaternion, hinge axis, damping, finger ratio,
    // angle limits and the reference keyframe angle (rad). The pelvis is free.
    constant Real hinges[63,15]=[
      0,0,0,1,0,0,0,0,0,1,1.0,1,-2.61799,2.61799,0.00341274; // waist_yaw
      0,0,0,1,0,0,0,1,0,0,0.5,1,-0.349066,0.349066,-0.00772311; // waist_roll
      -0.02,0,0.005,1,0,0,0,0,1,0,0.8,1,-0.488692,0.418879,-0.0568264; // waist_pitch
      0.0303,0,0.28896,1,0,0,0,0,0,1,1.0,1,-1.0472,1.0472,-0.013721; // head_yaw
      0,0,0.23063,1,0,0,0,0,1,0,1.0,1,-0.436332,0.261799,0.0149671; // ultra_head_pitch
      0.0303,0.148225,0.283818,0.999048,0.0436194,0,0,0,1,0,1.5,1,-2.87979,2.87979,0.290207; // left_shoulder_pitch
      0,0.059,0,0.999048,-0.0436194,0,0,1,0,0,1.5,1,-0.0872665,2.61799,0.105228; // left_shoulder_roll
      0,0.01,-0.1475,1,0,0,0,0,0,1,1.0,1,-2.79253,2.79253,-0.0130171; // left_shoulder_yaw
      0.01,0,-0.1325,1,0,0,0,0,1,0,1.0,1,-0.959931,1.74533,0.832663; // left_elbow
      0.129,0,-0.01,1,0,0,0,1,0,0,1.0,1,-2.79253,2.79253,-0.720453; // left_wrist_roll
      0.06,0,0,1,0,0,0,0,1,0,1.0,1,-1.62316,1.62316,0.0109519; // left_wrist_pitch
      0.046,0,0,1,0,0,0,0,0,1,1.0,1,-1.62316,1.62316,0.00915717; // left_wrist_yaw
      0.094851,0,0.018529,0.5,-0.5,0.5,-0.5,1,0,0,0.01,1,-1.12137,0.0296706,-0.5459; // L_thumb_roll
      0.020033,-0.004292,0.00075,1,0,0,0,0,0,1,0.01,1,-0.0453786,1.64235,0.7985; // L_thumb_abad
      0,-0.0265,-0.0058001,1,0,0,0,1,0,0,0.01,1,-0.841598,0,-0.4208; // L_thumb_mcp
      0,-0.036229,0.0026606,1,0,0,0,1,0,0,0.01,1.33,-1.13446,0,-0.5597; // L_thumb_pip
      0,-0.026054,-0.008672,1,0,0,0,1,0,0,0.01,1.3,-1.13446,0,-0.5470; // L_thumb_dip
      0.142423,0.00069782,0.026958,0.5,-0.5,0.5,-0.5,1,0,0,0.01,1,0,0.164061,0.0820; // L_index_abad
      0.001025,0,0.017575,1,0,0,0,0,1,0,0.01,1,0,1.48353,0.7418; // L_index_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // L_index_dip
      0.161998,0.0021728,0.0079501,0.5,-0.5,0.5,-0.5,0,1,0,0.01,1,0,1.48353,0.7418; // L_middle_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // L_middle_dip
      0.142423,0.0021978,-0.01105,0.5,-0.5,0.5,-0.5,1,0,0,0.01,1,-0.169297,0,-0.0846; // L_ring_abad
      0.001025,0,0.017575,1,0,0,0,0,1,0,0.01,1,0,1.48353,0.7418; // L_ring_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // L_ring_dip
      0.137423,0.00069782,-0.03005,0.5,-0.5,0.5,-0.5,1,0,0,0.01,1,-0.185005,0,-0.0925; // L_pinky_abad
      0.001025,0,0.017575,1,0,0,0,0,1,0,0.01,1,0,1.48353,0.7418; // L_pinky_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // L_pinky_dip
      0.0303,-0.148225,0.283818,0.999048,-0.0436194,0,0,0,1,0,1.5,1,-2.87979,2.87979,0.290207; // right_shoulder_pitch
      0,-0.059,0,0.999048,0.0436194,0,0,1,0,0,1.5,1,-2.61799,0.0872665,-0.105228; // right_shoulder_roll
      0,-0.01,-0.1475,1,0,0,0,0,0,1,1.0,1,-2.79253,2.79253,0.0130171; // right_shoulder_yaw
      0.01,0,-0.1325,1,0,0,0,0,1,0,1.0,1,-0.959931,1.74533,0.832663; // right_elbow
      0.129,0,-0.01,1,0,0,0,1,0,0,1.0,1,-2.79253,2.79253,0.720453; // right_wrist_roll
      0.06,0,0,1,0,0,0,0,1,0,1.0,1,-1.62316,1.62316,0.0109519; // right_wrist_pitch
      0.046,0,0,1,0,0,0,0,0,1,1.0,1,-1.62316,1.62316,-0.00915717; // right_wrist_yaw
      0.094851,0,0.018529,0.5,0.5,0.5,0.5,1,0,0,0.01,1,-0.0296706,1.12137,0.5459; // R_thumb_roll
      0.020033,0.004292,0.00075,1,0,0,0,0,0,1,0.01,1,-1.64235,0.0453786,-0.7985; // R_thumb_abad
      0,0.0265,-0.0058001,1,0,0,0,1,0,0,0.01,1,0,0.841598,0.4208; // R_thumb_mcp
      0,0.036229,0.0026606,1,0,0,0,1,0,0,0.01,1.33,0,1.13446,0.5597; // R_thumb_pip
      0,0.026054,-0.008672,1,0,0,0,1,0,0,0.01,1.3,0,1.13446,0.5470; // R_thumb_dip
      0.142423,-0.00069782,0.026958,0.5,0.5,0.5,0.5,1,0,0,0.01,1,-0.164061,0,-0.0820; // R_index_abad
      0.001025,0,0.017575,1,0,0,0,0,1,0,0.01,1,0,1.48353,0.7418; // R_index_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // R_index_dip
      0.161998,-0.0021728,0.0079501,0.5,0.5,0.5,0.5,0,1,0,0.01,1,0,1.48353,0.7418; // R_middle_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // R_middle_dip
      0.142423,-0.0021978,-0.01105,0.5,0.5,0.5,0.5,1,0,0,0.01,1,0,0.169297,0.0846; // R_ring_abad
      0.001025,0,0.017575,1,0,0,0,0,1,0,0.01,1,0,1.48353,0.7418; // R_ring_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // R_ring_dip
      0.137423,-0.00069782,-0.03005,0.5,0.5,0.5,0.5,1,0,0,0.01,1,0,0.185005,0.0925; // R_pinky_abad
      0.001025,0,0.017575,1,0,0,0,0,1,0,0.01,1,0,1.48353,0.7418; // R_pinky_pip
      -0.0014266,0,0.036,1,0,0,0,0,1,0,0.01,1.097,0,1.75406,0.8137; // R_pinky_dip
      0,0.122983,-0.178753,0.991445,-0.130526,0,0,0,1,0,1.0,1,-2.51327,2.93215,-0.202414; // left_hip_pitch
      0,0.0113163,-0.042233,0.991445,0.130526,0,0,1,0,0,1.0,1,-0.523599,1.48353,0.010857; // left_hip_roll
      0,0,0,1,0,0,0,0,0,1,1.0,1,-2.72271,2.72271,-0.0621959; // left_hip_yaw
      0,0,-0.37,1,0,0,0,0,1,0,2.0,1,-0.122173,2.53073,0.236535; // left_knee
      0,0.0015,-0.415,1,0,0,0,0,1,0,2.0,1,-0.907571,0.523599,-0.113223; // left_ankle_pitch
      0,0,0,1,0,0,0,1,0,0,2.0,1,-0.349066,0.349066,-0.0135293; // left_ankle_roll
      0,-0.122983,-0.178753,0.991445,0.130526,0,0,0,1,0,1.0,1,-2.51327,2.93215,-0.202414; // right_hip_pitch
      -0.00109999,-0.0113163,-0.042233,0.991445,-0.130526,0,0,1,0,0,1.0,1,-1.48353,0.523599,-0.010857; // right_hip_roll
      0,0,0,1,0,0,0,0,0,1,1.0,1,-2.72271,2.72271,0.0621959; // right_hip_yaw
      0,0,-0.37,1,0,0,0,0,1,0,2.0,1,-0.122173,2.53073,0.236535; // right_knee
      0,-0.0015,-0.415,1,0,0,0,0,1,0,2.0,1,-0.907571,0.523599,-0.113223; // right_ankle_pitch
      0,0,0,1,0,0,0,1,0,0,2.0,1,-0.349066,0.349066,0.0135293]; // right_ankle_roll

    constant Real sole[13,3]=[
      0.185,0,-0.043;
      -0.084,0,-0.057;
      0.145,0.044,-0.055;
      0.145,-0.044,-0.055;
      0.065,0.051,-0.057;
      0.065,-0.051,-0.057;
      -0.037,0.036,-0.057;
      -0.037,-0.036,-0.057;
      0.105,0.051,-0.057;
      0.105,-0.051,-0.057;
      0.04,0,-0.057;
      0,-0.033,-0.055;
      0,0.033,-0.055];

    // Position and orientation of the chest, waist, head and hand sensors.
    constant Real optics[10,7]=[
      0.148942,4.25893e-05,0.215261,0.939693,0,0.34202,0; // chest-d457
      0.124481,0,-0.0322505,0.843391,0,0.5373,0; // waist-d415
      0.0303,-0.137204,0.187746,0.993572,0.113203,0,0; // torso-fisheye
      0.0199259,0,0.137545,1,0,0,0; // neck-mid360
      0.0919826,0,-0.0302207,0.992736,0,0.120313,0; // head-stereo
      0.0150035,0.0748998,0.0297029,0.999381,-0.0259018,-0.00888246,-0.022088; // head-fisheye-left
      0.0150035,-0.0748998,0.0297029,0.999377,0.0259109,-0.00929816,0.0220772; // head-fisheye-right
      -0.0788452,0,0.0384247,0.997777,0,-0.0666402,0; // head-fisheye-rear
      0.04,-0.007,0.095,0.938687,0.0862532,0.137101,-0.304352; // left-wrist-d405
      0.04,0.007,0.095,0.938687,-0.0862532,0.137101,0.304352]; // right-wrist-d405

    function inertias "Express the principal inertias about each link's frame origin"
      input Real properties[:,11];
      output Real tensors[size(properties,1),6,6];
    algorithm
      for i in 1:size(properties,1) loop
        tensors[i,:,:]:=Rumoca.MultiBodyLie.Math.principalSpatialInertia(
          properties[i,1],properties[i,2:4],Quat.normalize(properties[i,5:8]),properties[i,9:11]);
      end for;
    end inertias;

    function rotations
      input Real frames[:,4];
      output Real matrices[size(frames,1),3,3];
    algorithm
      for i in 1:size(frames,1) loop
        matrices[i,:,:]:=Quat.to_DCM(Quat.normalize(frames[i,:]));
      end for;
    end rotations;

    function unitQuaternions
      input Real frames[:,4];
      output Real orientations[size(frames,1),4];
    algorithm
      for i in 1:size(frames,1) loop
        orientations[i,:]:=Quat.normalize(frames[i,:]);
      end for;
    end unitQuaternions;

    function coordinates "The finger segments coupled to a knuckle follow it immediately"
      input Real ratios[:];
      output Integer index[size(ratios,1)];
    algorithm
      index[1]:=1;
      for i in 2:size(ratios,1) loop
        index[i]:=index[i-1]+(if ratios[i]==1 then 1 else 0);
      end for;
    end coordinates;

    function reducedTree "Remove the duplicate finger coordinates from the velocity tree"
      input Integer parents[:];
      input Integer index[size(parents,1)];
      input Integer dofs;
      output Integer reduced[dofs];
    algorithm
      reduced:=fill(0,dofs);
      for i in 2:size(parents,1) loop
        if index[i]<>index[parents[i]] then
          reduced[index[i]]:=index[parents[i]];
        end if;
      end for;
    end reducedTree;

    function independentJoints "Intersect the physical joint limits and retain the driven joint's initial angle"
      input Real joints[:,15];
      input Integer index[size(joints,1)+6];
      input Integer count;
      output Real limits[count,3];
    protected
      Integer j;
    algorithm
      limits:=zeros(count,3);
      for i in 1:size(joints,1) loop
        j:=index[i+6]-6;
        if joints[i,12]==1 then
          limits[j,:]:=joints[i,13:15];
        else
          limits[j,1]:=max(limits[j,1],joints[i,13]/joints[i,12]);
          limits[j,2]:=min(limits[j,2],joints[i,14]/joints[i,12]);
        end if;
      end for;
    end independentJoints;

    function slots "Each projected ancestor occupies its depth in the reduced row"
      input Integer rows[:];
      input Integer columns[size(rows,1)];
      input Integer index[:];
      input Integer starts[:];
      output Integer target[size(rows,1)];
    protected
      Integer column;
    algorithm
      for i in 1:size(rows,1) loop
        column:=index[columns[i]];
        target[i]:=starts[index[rows[i]]]+starts[column+1]-starts[column]-1;
      end for;
    end slots;

    function weights "Count both symmetric entries when a coupled pair falls on the diagonal"
      input Integer rows[:];
      input Integer columns[size(rows,1)];
      input Integer index[:];
      output Real weight[size(rows,1)];
    algorithm
      for i in 1:size(rows,1) loop
        weight[i]:=if rows[i]<>columns[i] and index[rows[i]]==index[columns[i]] then 2 else 1;
      end for;
    end weights;

    annotation(Documentation(info="<html>
<p>Each of the 64 link rows contains mass in kg, three centre coordinates in metres, a
scalar-first principal-to-link quaternion and three principal moments in kg·m². A zero parent
marks the root.</p>
</html>"));
  end P1;

  constant Real p1Ratio[69]=cat(1,ones(6),P1.hinges[:,12]);
  constant Integer p1Coordinate[69]=P1.coordinates(p1Ratio);
  constant Integer p1FullParent[69]=Rumoca.LinearAlgebra.Sparse.TreeLDL.expandRoot(P1.parent,6);
  constant Integer p1FullStart[70]=Rumoca.LinearAlgebra.Sparse.TreeLDL.rowStarts(p1FullParent);
  constant Integer p1FullCount=946;
  constant Integer p1FullRow[p1FullCount]=Rumoca.LinearAlgebra.Sparse.TreeLDL.rowIndices(p1FullStart,p1FullCount);
  constant Integer p1FullColumn[p1FullCount]=Rumoca.LinearAlgebra.Sparse.TreeLDL.columnIndices(p1FullParent,p1FullCount,p1FullStart);
  constant Integer p1Dofs=57;
  constant Integer p1Reduced[p1Dofs]=P1.reducedTree(p1FullParent,p1Coordinate,p1Dofs);
  constant Integer p1Starts[p1Dofs+1]=Rumoca.LinearAlgebra.Sparse.TreeLDL.rowStarts(p1Reduced);
  constant Integer p1Count=714;
  constant Integer p1Columns[p1Count]=Rumoca.LinearAlgebra.Sparse.TreeLDL.columnIndices(p1Reduced,p1Count,p1Starts);
  constant Real p1Angles[p1Dofs-6,3]=P1.independentJoints(P1.hinges,p1Coordinate,p1Dofs-6);

  extends System(final rig(
    bodies=64,joints=p1Dofs-6,parent=P1.parent,
    offset=P1.hinges[:,1:3],mount=P1.rotations(P1.hinges[:,4:7]),
    axis=P1.hinges[:,8:10],inertia=P1.inertias(P1.links),
    angleOffset=zeros(63),armature=zeros(63),damping=P1.hinges[:,11],
    coordinate=p1Coordinate,multiplier=p1Ratio,
    physicalEntries=p1FullCount,entries=p1Count,rowStart=p1Starts,column=p1Columns,
    targetSlot=P1.slots(p1FullRow,p1FullColumn,p1Coordinate,p1Starts),
    multiplicity=P1.weights(p1FullRow,p1FullColumn,p1Coordinate),
    jointRange=p1Angles[:,1:2],initialPosition=cat(1,{0,0,1.2,1,0,0,0},p1Angles[:,3]),
    spheres=26,sphereBody=cat(1,fill(58,13),fill(64,13)),
    sphereRadius=fill(0.015,26),sphereCentre=cat(1,P1.sole,P1.sole),
    imuCount=2,imuBody={1,4},imuOffset=[0.00437,0,-0.21165;0,0,0.11185],
    imuQuaternion=fill({1,0,0,0},2),
    lidarIndex=4,opticalCount=10,opticalBody={4,4,4,5,6,6,6,6,13,36},
    opticalOffset=P1.optics[:,1:3],opticalQuaternion=P1.unitQuaternions(P1.optics[:,4:7])),
    initialPosition=cat(1,spawn.positionENU+rig.initialPosition[1:3],
      Rumoca.LieGroups.SO3.Quat.product(spawn.orientation,rig.initialPosition[4:7]),
      rig.initialPosition[8:rig.joints+7]));
end P1System;
