// SPDX-License-Identifier: Apache-2.0
model MicroDuckArenaPolicyProbe "Pollen arena controller signals around the external ONNX model"
  input Real position[28] = cat(1,{0,0,0,1},zeros(20),{1,0,0,0});
  input Real velocity[26] = zeros(26);
  input Real home[14] = zeros(14);
  input Real gyroMount[4] = {1,0,0,0} "Sensor-to-trunk orientation";
  input Real previousAction[14] = zeros(14);
  input Real command[13] = zeros(13);
  input Real action[14] = zeros(14);
  output Real observation[61];
  output Real servoCommand[14];
protected
  Real rotation[3,3];
  Real sensorFromTrunk[3,3];
equation
  rotation = Rumoca.LieGroups.SO3.Quat.to_DCM(position[4:7]);
  sensorFromTrunk = transpose(Rumoca.LieGroups.SO3.Quat.to_DCM(gyroMount));
  observation[1:3] = sensorFromTrunk * velocity[4:6];
  observation[4:6] = -rotation[3,:];
  observation[7:20] = position[8:21] - home;
  observation[21:34] = velocity[7:20];
  observation[35:48] = previousAction;
  observation[49:61] = command;
  servoCommand = home + action;
end MicroDuckArenaPolicyProbe;
