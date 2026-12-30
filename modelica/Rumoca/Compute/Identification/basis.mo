// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function basis "Resource surfaces and a reproducible single hidden layer"
  input Real shape[12] "Dimensionless launch and work descriptors, normalized before fitting";
  input Real issueNs "Time to issue all dynamic instructions";
  input Real memoryNs "Time to transfer data";
  input Real dependencyNs "Critical path across resident waves";
  input Real dispatchNs "Fixed launch cost";
  input Real projection[31,13] "Shared output of initialize";
  input Real service[11] = zeros(11) "Optional alternative service regime from ChainGrid";
  output Real analytic[32] "Coefficients of a log-linear resource calibration";
  output Real hidden[32] "Frozen tanh features for direct or residual regression";
  output Real baseNs "Uncalibrated physical prediction";
protected
  Real z;
  Real pressureNs;
algorithm
  // Keep the independent-partition roofline as the zero-weight model.
  // The log ratio learns how much of the shared-service cost is exposed.
  baseNs := if service[1]>0 then service[1] else
    max(1,dispatchNs + max(issueNs,max(memoryNs,dependencyNs)));
  pressureNs := max(baseNs,service[2]);
  analytic := zeros(32);
  analytic[1] := 1;
  analytic[2] := max(issueNs,service[3])/pressureNs;
  analytic[3] := max(memoryNs,service[4])/pressureNs;
  analytic[4] := max(dependencyNs,service[5])/pressureNs;
  analytic[5] := dispatchNs/pressureNs;
  analytic[6] := log(pressureNs/1000);
  analytic[7] := shape[6];
  analytic[8] := shape[7];
  analytic[9] := shape[8];
  analytic[10] := shape[9];
  analytic[11] := service[6]/pressureNs;
  analytic[12] := service[7]/pressureNs;
  analytic[13] := shape[11];

  // Weight round utilization and arithmetic fractions by the resources
  // they can affect. Short chains expose setup and load latency.
  analytic[14] := service[8]*analytic[2];
  analytic[15] := service[8]*analytic[4];
  analytic[16] := service[9]*analytic[2];
  analytic[17] := service[10]*analytic[4];
  analytic[18] := service[9]*analytic[5];
  analytic[19] := shape[7]*analytic[2];
  analytic[20] := shape[12]*analytic[2];
  analytic[21] := shape[12]*analytic[4];
  analytic[22] := shape[6]*analytic[2];
  analytic[23] := shape[6]*analytic[4];
  analytic[24] := shape[5]*analytic[2];
  analytic[25] := shape[5]*analytic[5];
  analytic[26] := analytic[2]*analytic[4];
  analytic[27] := analytic[2]*analytic[5];
  analytic[28] := analytic[4]*analytic[5];
  analytic[29] := service[11]*log(pressureNs/baseNs);
  analytic[30] := shape[9]*analytic[2];
  analytic[31] := shape[9]*analytic[4];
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
