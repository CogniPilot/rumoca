// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from Pollen Robotics' microduck_rl at
// https://github.com/pollen-robotics/microduck_rl/tree/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf
// (tasks/microduck_velocity_env_cfg.py, tasks/mdp.py) and mjlab 1.3.0
// (tasks/velocity/velocity_env_cfg.py, envs/mdp/observations.py,
// tasks/velocity/mdp/observations.py, utils/lab_api/math.py,
// utils/noise/noise_cfg.py, utils/buffers/delay_buffer.py), both Apache-2.0.
within;
model PollenObservations "Post-step inputs of the Pollen flat walking actor and critic"
  function rotateImu "mjlab quat_apply, including the constant per-world mounting error"
    input Real quat[4] "wxyz";
    input Real x[3];
    output Real y[3];
  protected
    Real t[3];
  algorithm
    t[1] := (quat[3]*x[3] - quat[4]*x[2])*2;
    t[2] := (quat[4]*x[1] - quat[2]*x[3])*2;
    t[3] := (quat[2]*x[2] - quat[3]*x[1])*2;
    y[1] := x[1] + quat[1]*t[1] + (quat[3]*t[3] - quat[4]*t[2]);
    y[2] := x[2] + quat[1]*t[2] + (quat[4]*t[1] - quat[2]*t[3]);
    y[3] := x[3] + quat[1]*t[3] + (quat[2]*t[2] - quat[3]*t[1]);
  end rotateImu;

  function noisy
    input Real x, unitDraw, radius;
    output Real y;
  algorithm
    y := x + (unitDraw * (2 * radius) - radius);
  end noisy;

  function advance "Noise precedes delay. Only the latest corrupted samples must persist"
    input Real velocity[21], sensor[43], misalignment[4], prior[27], draws[40], reset;
    output Real current[27];
  protected
    Real gyro[3], gravity[3], age, phase;
  algorithm
    gyro := rotateImu(misalignment,sensor[32:34]);
    gravity := rotateImu(misalignment,sensor[35:37]);
    for i in 1:3 loop
      current[i] := noisy(gyro[i],draws[i],0.03);
      current[3+i] := noisy(gravity[i],draws[3+i],0.01);
    end for;
    for i in 1:15 loop
      current[6+i] := noisy(velocity[6+i],draws[21+i],0.25);
    end for;
    // The two IMU terms refresh a binary lag independently every 64 steps.
    // Reset clears lag and age and draws a fresh phase before the first append.
    for i in 1:2 loop
      phase := if reset > 0 then floor(64 * draws[38+i]) else prior[23+i];
      age := if reset > 0 then 0 else prior[25+i];
      current[21+i] := if age + phase == 0 or age + phase == 64 then
        (if draws[36+i] < 0.5 then 0 else 1) else (if reset > 0 then 0 else prior[21+i]);
      current[23+i] := phase;
      current[25+i] := if age == 63 then 0 else age + 1;
    end for;
  end advance;

  function policy "Corrupted sensors, unfiltered commands and most recent policy action"
    input Real position[22], home[15], bias[15], action[15], command[14];
    input Real prior[27], current[27], draws[40], reset;
    output Real obs[65];
  algorithm
    for i in 1:3 loop
      obs[i] := if reset > 0 or current[22] == 0 then current[i] else prior[i];
      obs[3+i] := if reset > 0 or current[23] == 0 then current[3+i] else prior[3+i];
    end for;
    for i in 1:15 loop
      obs[6+i] := noisy((position[7+i] + bias[i]) - home[i],draws[6+i],0.001);
      // Fixed one-step encoder delay. A fresh episode backfills from the first sample.
      obs[21+i] := if reset > 0 then current[6+i] else prior[6+i];
      obs[36+i] := if reset > 0 then 0 else action[i];
    end for;
    obs[52:65] := command;
  end policy;

  function finiteOrZero "Only Pollen's privileged sensor wrappers sanitize nonfinite data"
    input Real x;
    output Real y;
  algorithm
    y := if abs(x) <= 3.4028234663852886e38 then x else 0;
  end finiteOrZero;

  function forceMagnitude "The binary32 CUDA target evaluates this with log1pf"
    input Real x;
    output Real y;
  algorithm
    y := log(abs(x) + 1);
  end forceMagnitude;

  function privileged "Clean joint and base signals plus terrain, timer and contact features"
    input Real position[22], velocity[21], home[15], action[15], command[14];
    input Real sensor[43], timers[4], magnitude[6], reset;
    output Real obs[80];
  algorithm
    obs[1:3] := sensor[29:31];
    obs[4:6] := sensor[41:43];
    obs[7:9] := sensor[35:37];
    for i in 1:15 loop
      obs[9+i] := position[7+i] - home[i];
      obs[24+i] := velocity[6+i];
      obs[39+i] := if reset > 0 then 0 else action[i];
    end for;
    obs[55:57] := command[1:3];
    for i in 1:2 loop
      obs[57+i] := finiteOrZero(sensor[37+i]);
      obs[59+i] := finiteOrZero(timers[i]);
      obs[61+i] := if sensor[20+i] > 0 then 1 else 0;
    end for;
    for i in 1:6 loop
      obs[63+i] := finiteOrZero(if sensor[22+i] < 0 then -magnitude[i] else magnitude[i]);
    end for;
    obs[70:80] := command[4:14];
  end privileged;

  input Real position[22] = zeros(22), velocity[21] = zeros(21);
  input Real home[15] = zeros(15), bias[15] = zeros(15), misalignment[4] = {1,0,0,0};
  input Real action[15] = zeros(15), command[14] = zeros(14) "Twist, head, body and mouth";
  input Real sensor[43] = zeros(43), timers[4] = zeros(4), reset = 0;
  input Real prior[27] = zeros(27) "Gyro, gravity, joint velocity, lag pair, phase pair, age pair";
  input Real draws[40] = fill(0.5,40) "Unit draws for gyro, gravity, position, velocity, lags and reset phases";
  output Real current[27], actor[65], critic[80];
protected
  Real magnitude[6];
equation
  current = advance(velocity,sensor,misalignment,prior,draws,reset);
  actor = policy(position,home,bias,action,command,prior,current,draws,reset);
  for i in 1:6 loop
    magnitude[i] = forceMagnitude(sensor[22+i]);
  end for;
  critic = privileged(position,velocity,home,action,command,sensor,timers,magnitude,reset);
end PollenObservations;
