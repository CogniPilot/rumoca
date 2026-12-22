within RumPakStd.Entities.Multirotor.Rdd2;
model ArduPilotPlant "RDD2 plant for software-in-the-loop flight: commands.motor[4] (0..1, quad-X order) is the input"
  extends RumPakStd.Entities.Multirotor.Rdd2.Plant;
  output Real positionEnu[3] = dynamics.p "World position ENU [m]";
  output Real velocityBodyFlu[3] = dynamics.v_b "Body velocity FLU [m/s]";
  output Real bodyToWorld[3, 3] = dynamics.R "Direction cosine matrix, body FLU to world ENU";
  output Real gyroFlu[3] = imu.angularVelocityBodyFlu_rad_s "Body rates FLU [rad/s]";
  output Real specificForceFlu[3] = imu.specificForceBodyFlu_m_s2 "Specific force FLU [m/s2]";
  output Real rotorSpeed[4] = motorOmega_rad_s "Rotor speeds [rad/s]";
end ArduPilotPlant;
