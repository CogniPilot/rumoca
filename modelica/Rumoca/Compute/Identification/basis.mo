// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function basis "Resource surfaces and a reproducible single hidden layer"
  input Real shape[12] "Dimensionless launch and work descriptors, normalized before fitting";
  input Real issueNs "Time to issue all dynamic instructions";
  input Real memoryNs "Time to transfer data";
  input Real dependencyNs "Critical path across resident waves";
  input Real dispatchNs "Fixed launch cost";
  input Real projection[31,13] "Shared output of initialize";
  output Real analytic[32] "Coefficients of a log-linear resource calibration";
  output Real hidden[32] "Frozen tanh features for direct or residual regression";
  output Real baseNs "Uncalibrated physical prediction";
protected
  Real z;
algorithm
  // Each fraction is dimensionless. Fixed overhead dominates small
  // launches and becomes negligible in the saturated regime.
  baseNs := max(1,dispatchNs + max(issueNs,max(memoryNs,dependencyNs)));
  analytic := zeros(32);
  analytic[1] := 1;
  analytic[2] := issueNs/baseNs;
  analytic[3] := memoryNs/baseNs;
  analytic[4] := dependencyNs/baseNs;
  analytic[5] := dispatchNs/baseNs;
  analytic[6] := log(baseNs/1000);
  analytic[7] := shape[6];
  analytic[8] := shape[7];
  analytic[9] := shape[8];
  analytic[10] := shape[9];
  // A wide launch with only one useful warp in each block does not
  // hide the same latency as a full block. Weight these effects by the
  // dominant resource so idle capacity never charges the launch twice.
  analytic[11] := shape[7]*analytic[2];
  analytic[12] := shape[6]*analytic[2];
  analytic[13] := shape[9]*analytic[2];
  analytic[14] := shape[3]*analytic[2];
  analytic[15] := shape[3]*analytic[4];
  analytic[16] := shape[3]*analytic[5];
  analytic[17] := shape[10]*analytic[2];
  analytic[18] := shape[10]*analytic[4];
  analytic[19] := shape[11]*analytic[2];
  analytic[20] := shape[11]*analytic[4];
  analytic[21] := shape[7]*shape[9];
  analytic[22] := shape[9]*shape[9];
  analytic[23] := shape[12]*analytic[4];
  analytic[24] := shape[12]*analytic[2];
  analytic[25] := shape[8]*analytic[4];
  analytic[26] := analytic[2]*analytic[4];
  analytic[27] := analytic[2]*analytic[5];
  analytic[28] := analytic[4]*analytic[5];
  analytic[29] := analytic[4]*analytic[4];
  analytic[30] := shape[5]*analytic[2];
  analytic[31] := shape[5]*analytic[5];
  analytic[32] := shape[6]*analytic[5];
  hidden[1] := 1;
  for i in 1:31 loop
    z := projection[i,1];
    for j in 1:12 loop
      z := z+shape[j]*projection[i,j+1];
    end for;
    hidden[i+1] := tanh(z);
  end for;
end basis;
