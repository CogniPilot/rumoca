
// Generated from RumPakStd_Worlds_MovingCompany_ReplayAudio by build-render-lod.mjs.
const {min,max,sqrt,abs,sin,cos,exp,atan2,floor} = Math;
const select=(a,b,useB)=>useB?b:a;
export function evaluate(inputs) {
  const p=[], y=[];
  p[7] = inputs["armSpeed"];
  p[3] = inputs["beginReplay"];
  p[4] = inputs["boxGap"];
  p[0] = inputs["clockSeconds"];
  p[1] = inputs["elapsed"];
  p[22] = inputs["firstFootBefore"];
  p[2] = inputs["fullCarry"];
  p[10] = inputs["groundedBefore"];
  p[11] = inputs["impactAge"];
  p[15] = inputs["leftBefore"];
  p[13] = inputs["leftGap"];
  p[19] = inputs["leftPeakBefore"];
  p[17] = inputs["leftWasUp"];
  p[12] = inputs["liftAge"];
  p[5] = inputs["previousGap"];
  p[9] = inputs["priorDown"];
  p[8] = inputs["priorSpeed"];
  p[21] = inputs["raisedBefore"];
  p[16] = inputs["rightBefore"];
  p[14] = inputs["rightGap"];
  p[20] = inputs["rightPeakBefore"];
  p[18] = inputs["rightWasUp"];
  p[6] = inputs["travel"];
  p[23] = inputs["whistledBefore"];
  y[0] = max(p[1], 0.0001);
  y[1] = select((0.0), (1.0), (select((0.0), (select(0.0, 1.0, (p[1]) <= (0.18))), (select(0.0, 1.0, (p[1]) > (0.0))) != 0.0)) != 0.0);
  y[16] = select((0.0), (1.0), (select(0.0, 1.0, (p[4]) <= (select((0.012), (0.028), (select(0.0, 1.0, (p[10]) > (0.0))) != 0.0)))) != 0.0);
  y[13] = ((0.8) + (min(1.0, ((p[7]) * (0.25)))));
  y[3] = select((0.0), (p[2]), (select((0.0), (select(0.0, 1.0, (p[0]) < (0.18))), (select(0.0, 1.0, (p[3]) > (0.0))) != 0.0)) != 0.0);
  y[17] = ((((y[1]) * (p[6]))) / (y[0]));
  y[18] = ((((y[1]) * (((p[5]) - (p[4]))))) / (y[0]));
  y[12] = ((((y[1]) * (0.13))) * (min(1.0, ((max(0.0, ((p[7]) - (0.25)))) / (2.0)))));
  y[21] = ((y[1]) * (max(((((p[15]) - (p[13]))) / (y[0])), ((p[19]) * (exp((-(((y[0]) / (0.09))))))))));
  y[22] = ((y[1]) * (max(((((p[16]) - (p[14]))) / (y[0])), ((p[20]) * (exp((-(((y[0]) / (0.09))))))))));
  y[19] = select((select((((y[1]) * (p[17]))), (0.0), (select(0.0, 1.0, (p[13]) <= (0.009))) != 0.0)), (1.0), (select(0.0, 1.0, (p[13]) > (0.022))) != 0.0);
  y[20] = select((select((((y[1]) * (p[18]))), (0.0), (select(0.0, 1.0, (p[14]) <= (0.009))) != 0.0)), (1.0), (select(0.0, 1.0, (p[14]) > (0.022))) != 0.0);
  y[23] = select((0.0), (((y[1]) * (((p[21]) + (y[0]))))), (select(0.0, 1.0, (p[4]) > (0.5))) != 0.0);
  y[10] = ((y[16]) * (min(0.6, max(0.0, ((((y[17]) - (0.045))) * (0.68))))));
  y[11] = ((0.7) + (min(1.1, y[17])));
  y[8] = select((0.0), (((y[1]) * (min(1.0, ((0.24) + (((0.38) * (max(y[18], p[9]))))))))), (select((0.0), (select(0.0, 1.0, (p[11]) > (0.14))), (select((0.0), (select(0.0, 1.0, (max(y[18], p[9])) > (0.2))), (select((0.0), (select(0.0, 1.0, (y[16]) > (0.0))), (select(0.0, 1.0, (p[10]) < (0.5))) != 0.0)) != 0.0)) != 0.0)) != 0.0);
  y[9] = select((0.0), (((y[1]) * (min(1.0, ((0.43) - (((0.35) * (y[18])))))))), (select((0.0), (select(0.0, 1.0, (p[12]) > (0.3))), (select((0.0), (select(0.0, 1.0, (y[18]) < (-0.055))), (select((0.0), (select(0.0, 1.0, (y[16]) < (0.5))), (select(0.0, 1.0, (p[10]) > (0.0))) != 0.0)) != 0.0)) != 0.0)) != 0.0);
  y[5] = select((0.0), (min(1.0, ((0.27) + (((0.87) * (y[21])))))), (select((0.0), (select(0.0, 1.0, (y[21]) > (0.055))), (select((0.0), (select(0.0, 1.0, (y[19]) < (0.5))), (select(0.0, 1.0, (p[17]) > (0.0))) != 0.0)) != 0.0)) != 0.0);
  y[6] = select((0.0), (min(1.0, ((0.27) + (((0.87) * (y[22])))))), (select((0.0), (select(0.0, 1.0, (y[22]) > (0.055))), (select((0.0), (select(0.0, 1.0, (y[20]) < (0.5))), (select(0.0, 1.0, (p[18]) > (0.0))) != 0.0)) != 0.0)) != 0.0);
  y[7] = select((0.0), (((y[1]) * (min(1.0, ((0.25) + (((0.65) * (((y[17]) - (p[8])))))))))), (select((0.0), (select(0.0, 1.0, (p[11]) > (0.18))), (select((0.0), (select(0.0, 1.0, (((y[17]) - (p[8]))) > (0.105))), (select((0.0), (select(0.0, 1.0, (y[8]) < (0.001))), (select(0.0, 1.0, (y[16]) > (0.0))) != 0.0)) != 0.0)) != 0.0)) != 0.0);
  y[14] = ((1.01) - (((y[5]) * (0.145))));
  y[15] = ((1.01) - (((y[6]) * (0.145))));
  y[2] = select((select((0.0), (-1.0), (select(0.0, 1.0, (y[6]) > (0.0))) != 0.0)), (1.0), (select(0.0, 1.0, (y[5]) > (0.0))) != 0.0);
  y[24] = select((select((y[2]), (p[22]), (select(0.0, 1.0, (abs(p[22])) > (0.0))) != 0.0)), (0.0), (select(0.0, 1.0, (y[23]) <= (0.0))) != 0.0);
  y[4] = select((0.0), (((p[2]) * (0.82))), (select((0.0), (select(0.0, 1.0, (p[0]) > (3.0))), (select((0.0), (select(0.0, 1.0, (p[23]) < (0.5))), (select((0.0), (select(0.0, 1.0, (((y[24]) * (y[2]))) < (0.0))), (select(0.0, 1.0, (y[23]) > (0.65))) != 0.0)) != 0.0)) != 0.0)) != 0.0);
  y[25] = max(p[23], y[4]);
  return {
    "continuous": y[1],
    "down": y[18],
    "drag": y[10],
    "dragPitch": y[11],
    "dt": y[0],
    "firstFoot": y[24],
    "foot": y[2],
    "greeting": y[3],
    "grounded": y[16],
    "kick": y[7],
    "land": y[8],
    "left": y[5],
    "leftPeak": y[21],
    "leftPitch": y[14],
    "leftUp": y[19],
    "lift": y[9],
    "raised": y[23],
    "right": y[6],
    "rightPeak": y[22],
    "rightPitch": y[15],
    "rightUp": y[20],
    "servo": y[12],
    "servoPitch": y[13],
    "speed": y[17],
    "whistle": y[4],
    "whistled": y[25],
  };
}
