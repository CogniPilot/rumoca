// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Modelica adaptation of Mjlab-Velocity-Flat-MicroDuck by Pollen Robotics,
// https://github.com/pollen-robotics/microduck_rl at
// 5cb94acc14fdaeca0e0e2b20e076b18761db0aaf (tasks/microduck_velocity_env_cfg.py,
// tasks/mdp.py, layout.py and robot/microduck/robot_walk.xml), and mjlab 1.3.0
// (tasks/velocity/mdp, envs/mdp, entity, sensor/contact_sensor.py,
// utils/lab_api/math.py and managers/reward_manager.py), both Apache-2.0.
// Sensor snapshots, curriculum and per-world histories are explicit ports.
// Sensor equations also adapt MuJoCo Warp 3.8.1 smooth.py, sensor.py and
// support.py, Copyright 2025 The Newton Developers, Apache-2.0.
within;
model PollenReward "Pollen flat walking at 50 Hz with four 5 ms sensor updates"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Rigid = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;

  constant Real home[15] = {0,-0.0873,-0.4579,-0.0049,0.453,
    0.3491,0.3491,0,0,0,0,0.0873,0.4579,0.0049,-0.453}
    "Left leg, neck pitch, head pitch/yaw/roll, mouth, right leg";

  function contactTimers "Update after every physics tick, including ticks 1 to 3"
    input Real previousTimers[4] "Clear on reset, set previousTime to the reset clock";
    input Real footFound[2] "Left and right ground contact counts";
    input Real physicsTime, previousTime "Consecutive times read from the simulation";
    output Real timers[4] "Current air L/R, then current contact L/R";
  protected
    Real elapsed;
  algorithm
    elapsed := physicsTime - previousTime;
    for i in 1:2 loop
      timers[i] := if footFound[i] > 0 then 0 else previousTimers[i] + elapsed;
      timers[2+i] := if footFound[i] > 0 then previousTimers[2+i] + elapsed else 0;
    end for;
  end contactTimers;

  function bodyVector "mjlab quat_apply_inverse, quaternion in wxyz order"
    input Real q[4], v[3];
    output Real b[3];
  protected
    Real t[3];
  algorithm
    t[1] := (q[3]*v[3] - q[4]*v[2])*2;
    t[2] := (q[4]*v[1] - q[2]*v[3])*2;
    t[3] := (q[2]*v[2] - q[3]*v[1])*2;
    b[1] := v[1] - q[1]*t[1] + (q[3]*t[3] - q[4]*t[2]);
    b[2] := v[2] - q[1]*t[2] + (q[4]*t[1] - q[2]*t[3]);
    b[3] := v[3] - q[1]*t[3] + (q[2]*t[2] - q[3]*t[1]);
  end bodyVector;

  function tickTimers "Integrating the binary32 clock before differencing matters for first-contact tests"
    input Real previousTimers[4], footFound[2], previousTime;
    output Real updated[5];
  algorithm
    updated[5] := previousTime + 0.005;
    updated[1:4] := contactTimers(previousTimers,footFound,updated[5],previousTime);
  end tickTimers;

  function groundCounts "Plane contact candidates in sole and corner order, zero margin and gap"
    input Real contacts[8,14];
    output Integer found[2];
  algorithm
    found := {0,0};
    for foot in 1:2 loop
      for i in 1:4 loop
        if contacts[4*(foot-1)+i,5] >= 0 and contacts[4*(foot-1)+i,1] < 0 then
          found[foot] := found[foot]+1;
        end if;
      end for;
    end for;
  end groundCounts;

  function projection "One Warp mat33-vector component in CUDA contraction order"
    input Real a[3], b[3];
    output Real product;
  algorithm
    product := fusedMultiplyAdd(a[3],b[3],fusedMultiplyAdd(a[1],b[1],a[2]*b[2]));
  end projection;

  function groundPointForce "Terrain first, sole second in the MuJoCo Warp contact pair"
    input Real frame[3,3], friction[2], edges[4];
    output Real force[3];
  protected
    Real directed[3];
  algorithm
    directed[1] := -((edges[1]+edges[2])+(edges[3]+edges[4]));
    directed[2] := -((edges[1]-edges[2])*friction[1]);
    directed[3] := -((edges[3]-edges[4])*friction[2]);
    for j in 1:3 loop
      force[j] := projection(frame[:,j],directed);
    end for;
  end groundPointForce;

  function groundForce "Decode four pyramidal edges and sum global contact forces for both feet"
    input Real contacts[8,14], material[2,14], edges[32] "Ground rows only, compacted by the solver";
    output Real force[6];
  protected
    Integer row, slot;
    Real point[3], frame[3,3];
  algorithm
    row := 1;
    force := zeros(6);
    for foot in 1:2 loop
      for i in 1:4 loop
        slot := 4*(foot-1)+i;
        if contacts[slot,5] >= 0 and contacts[slot,1] < 0 then
          for k in 1:3 loop
            frame[k,:] := contacts[slot,3*k+3:3*k+5];
          end for;
          point := groundPointForce(frame,material[foot,2:3],edges[row:row+3]);
          for j in 1:3 loop
            force[3*(foot-1)+j] := force[3*(foot-1)+j] + point[j];
          end for;
          row := row + 4;
        end if;
      end for;
    end for;
  end groundForce;

  function linkMotion "Warp com_vel and subtree_vel_forward for one dynamic body"
    input Real spatial[21,26] "21 motion axes with 17 compact body records";
    input Real velocity[21], mass, inertia[3];
    input Integer body "MuJoCo body id, 2 for the trunk and 3 to 17 for the branches";
    output Real data[21] "cvel, center velocity, linear momentum, spin, center and subtree COM";
  protected
    Integer first, last;
    Real v[6], principal[3], rotation[3,3];
  algorithm
    assert(body >= 2 and body <= 17,"Expected a MicroDuck dynamic body");
    v := zeros(6);
    for k in 1:6 loop
      v := Rigid.addVelocity(v,spatial[k,1:6],velocity[k]);
    end for;
    if body > 2 then
      last := Layout.bodyFirstAxis[body];
      first := Layout.massColumn[Layout.packedStart[last]+6];
      for k in 0:4 loop
        if first+k > last then
          break;
        end if;
        v := Rigid.addVelocity(v,spatial[first+k,1:6],velocity[first+k]);
      end for;
    end if;
    data[1:6] := v;
    data[16:18] := spatial[body,7:9];
    data[19:21] := spatial[body,14:16];
    data[7:9] := v[4:6] - Geometry.crossProduct(data[16:18]-spatial[2,14:16],v[1:3]);
    data[10:12] := mass*data[7:9];
    rotation := Frames.rotationMatrix(spatial[body,10:13]);
    for j in 1:3 loop
      principal[j] := projection(rotation[:,j],v[1:3])*inertia[j];
    end for;
    for j in 1:3 loop
      data[12+j] := projection(rotation[j,:],principal);
    end for;
  end linkMotion;

  function chainLinear "Reverse-depth linear pass for a leg or neck chain"
    input Real links[5,21], subtreeMass[5];
    output Real linear[6,3] "Momentum sent up to the trunk, then subtree velocities";
  protected
    Real momentum[3];
  algorithm
    momentum := links[5,10:12];
    for i in 5:-1:1 loop
      if i < 5 then
        momentum := links[i,10:12] + momentum;
      end if;
      linear[i+1,:] := momentum / max(1e-15,subtreeMass[i]);
    end for;
    linear[1,:] := momentum;
  end chainLinear;

  function trunkLinear
    input Real trunk[21], left[3], neck[3], right[3], subtreeMass;
    output Real linear[3];
  algorithm
    linear := (trunk[10:12] + left + neck + right) / max(1e-15,subtreeMass);
  end trunkLinear;

  function orbital "Contribution about a parent COM from one point mass or subtree"
    input Real position[3], center[3], velocity[3], centerVelocity[3], mass;
    output Real angular[3];
  algorithm
    angular := Geometry.crossProduct(position - center,(velocity - centerVelocity)*mass);
  end orbital;

  function chainAngular "Keep the two adds per parent in Warp _angular_momentum order"
    input Real links[5,21], linear[6,3], mass[5], subtreeMass[5];
    input Real trunkCenter[3], trunkVelocity[3];
    output Real toTrunk[2,3] "About the subtree COM, then the shift to the trunk COM";
  protected
    Real spin[3], shift[3];
  algorithm
    spin := links[5,13:15];
    for i in 5:-1:1 loop
      if i < 5 then
        shift := orbital(links[i+1,19:21],links[i,19:21],linear[i+2,:],linear[i+1,:],subtreeMass[i+1]);
        spin := links[i,13:15] + spin + shift;
      end if;
      spin := spin + orbital(links[i,16:18],links[i,19:21],links[i,7:9],linear[i+1,:],mass[i]);
    end for;
    toTrunk[1,:] := spin;
    toTrunk[2,:] := orbital(links[1,19:21],trunkCenter,linear[2,:],trunkVelocity,subtreeMass[1]);
  end chainAngular;

  function trunkAngular "Left, neck, right is a fixed order for siblings at both atomic adds"
    input Real trunk[21], linear[3], mass, left[2,3], neck[2,3], right[2,3];
    output Real angular[3];
  algorithm
    angular := trunk[13:15] + left[1,:] + neck[1,:] + right[1,:];
    angular := angular + left[2,:] + neck[2,:] + right[2,:];
    angular := angular + orbital(trunk[16:18],trunk[19:21],trunk[7:9],linear,mass);
  end trunkAngular;

  function baseImu "Velocimeter, gyro and accelerometer at the trunk's frame-mounted site"
    input Real trunk[21], spatial[6,6], velocity[6], acceleration[6];
    input Real gravity[3], site[3], rotation[3,3];
    output Real signals[9] "Angular velocity, linear velocity and proper acceleration";
  protected
    Real translation[6], cacc[6], offset[3], linear[3], measured[3];
  algorithm
    // MuJoCo Warp com_vel differentiates all three rotation axes after
    // translation and before rotation. rne_postconstraint then alternates
    // cdof_dot * qvel and cdof * qacc in increasing generalized axis order.
    translation := zeros(6);
    cacc := {0.0,0.0,0.0,-gravity[1],-gravity[2],-gravity[3]};
    for i in 1:3 loop
      translation := Rigid.addVelocity(translation,spatial[i,1:6],velocity[i]);
      cacc := Rigid.addVelocity(cacc,zeros(6),velocity[i]);
      cacc := Rigid.addVelocity(cacc,spatial[i,1:6],acceleration[i]);
    end for;
    for i in 4:6 loop
      cacc := Rigid.addVelocity(cacc,Rigid.motionCross(translation,spatial[i,1:6]),velocity[i]);
      cacc := Rigid.addVelocity(cacc,spatial[i,1:6],acceleration[i]);
    end for;
    offset := site - trunk[19:21];
    linear := trunk[4:6] - Geometry.crossProduct(offset,trunk[1:3]);
    measured := cacc[4:6] - Geometry.crossProduct(offset,cacc[1:3]);
    for j in 1:3 loop
      signals[j] := projection(rotation[:,j],trunk[1:3]);
      signals[3+j] := projection(rotation[:,j],linear);
      signals[6+j] := projection(rotation[:,j],measured);
    end for;
    signals[7:9] := signals[7:9] + Geometry.crossProduct(signals[1:3],signals[4:6]);
  end baseImu;

  function imuSignals "Extract the free base from the flat walker"
    input Real trunk[21], spatial[21,26], velocity[21], acceleration[21];
    input Real gravity[3], site[3], rotation[3,3];
    output Real signals[9];
  algorithm
    signals := baseImu(trunk,spatial[1:6,1:6],velocity[1:6],acceleration[1:6],gravity,site,rotation);
  end imuSignals;

  function rootSignals "World link velocity, local velocities, projected gravity and the MuJoCo gyro"
    input Real trunk[21], position[3], quaternion[4];
    output Real signals[18];
  protected
    Real imu[3,3];
  algorithm
    signals[1:3] := trunk[4:6] - Geometry.crossProduct(trunk[1:3],trunk[19:21] - position);
    signals[4:6] := trunk[1:3];
    signals[7:9] := bodyVector(quaternion,signals[1:3]);
    signals[10:12] := bodyVector(quaternion,signals[4:6]);
    signals[13:15] := bodyVector(quaternion,{0.0,0.0,-1.0});
    // The IMU site's local orientation in robot_walk.xml is the identity.
    imu := Frames.rotationMatrix(quaternion);
    for j in 1:3 loop
      signals[15+j] := projection(imu[:,j],trunk[1:3]);
    end for;
  end rootSignals;

  function soleSignals "Ankle site velocity in the world frame and flat-terrain ray height"
    input Real ankle[21], position[3], quaternion[4], trunkCenter[3];
    input Integer foot "Left 1 or right 2";
    output Real signals[3];
  protected
    Real site[3], velocity[3];
  algorithm
    site := Frames.transformPoint(position,quaternion,
      {0.0,if foot == 1 then -0.0238157 else 0.0238157,-0.0139728});
    velocity := ankle[4:6] - Geometry.crossProduct(ankle[1:3],trunkCenter - site);
    signals[1:2] := velocity[1:2];
    // Only the infinite z=0 plane belongs to group 0. The center and both
    // ring rays point down under yaw alignment, so all hit at the same z
    // or all miss. On a miss MJLab clamps frame_z to [0,max_distance].
    signals[3] := if site[3] < 0 then 0 else if site[3] > 1 then 1 else site[3];
  end soleSignals;

  function finite "Reject NaN and either infinity in the binary32 training domain"
    input Real x;
    output Boolean ok;
  algorithm
    ok := abs(x) <= 3.4028234663852886e38;
  end finite;

  function stateIsBad "Pollen robot_state_is_nan plus both ground sensor forces"
    input Real jointPosition[15], jointVelocity[15];
    input Real rootPosition[3], rootQuaternion[4], rootLinearWorld[3], rootAngularWorld[3];
    input Real footForce[6];
    output Boolean bad;
  protected
    Boolean ok;
  algorithm
    ok := finite(rootQuaternion[1]);
    for i in 1:3 loop
      ok := ok and finite(rootPosition[i]) and finite(rootQuaternion[i+1])
        and finite(rootLinearWorld[i]) and finite(rootAngularWorld[i])
        and finite(footForce[i]) and finite(footForce[i+3]);
    end for;
    for i in 1:15 loop
      ok := ok and finite(jointPosition[i]) and finite(jointVelocity[i]);
    end for;
    bad := not ok;
  end stateIsBad;

  function poseScore "Mean over ten leg joints. Walking and running share widths"
    input Real q[15], speed;
    output Real score;
  protected
    constant Real standing[5] = {0.1,0.05,0.15,0.15,0.1};
    constant Real walking[5] = {0.3,0.05,0.4,0.4,0.25};
    Real total, width;
  algorithm
    total := 0;
    for j in 1:2 loop
      for k in 1:5 loop
        width := if speed < 0.01 then standing[k] else walking[k];
        total := total + (q[10*(j-1)+k] - home[10*(j-1)+k])^2 / (width^2);
      end for;
    end for;
    score := exp(-(total/10));
  end poseScore;

  function jointPenalty "90% of each XML range about its midpoint, excluding head yaw"
    input Real q[15];
    output Real penalty;
  protected
    constant Real lower[15] = {
      -0.4363323129985824,-0.3839724354387667,-1.5707963267949117,
      -1.5707963267948992,-1.5707963267948992,-1.5707963267948966,
      -1.5707963267949108,-2.967059728390409,-0.4363323129985753,
      -0.08726646259973068,-0.5235987755982988,-0.3839724354387525,
      -1.5707963267948966,-1.5707963267948966,-1.5707963267948983};
    constant Real upper[15] = {
      0.5235987755982988,0.38397243543873827,1.5707963267948815,
      1.570796326794894,1.570796326794894,1.0471975511965976,
      1.5707963267948823,2.9670597283903115,0.4363323129985895,
      0.5235987755982846,0.4363323129985824,0.3839724354387525,
      1.5707963267948966,1.5707963267948966,1.5707963267948948};
    Real middle, radius, distance;
  algorithm
    penalty := 0;
    for i in 1:15 loop
      if i <> 8 then
        middle := (lower[i] + upper[i])/2;
        radius := 0.5*(upper[i] - lower[i])*0.9;
        distance := -min(q[i] - (middle - radius),0.0)
          + max(q[i] - (middle + radius),0.0);
        penalty := penalty + (if finite(q[i]) then distance else q[i]);
      end if;
    end for;
  end jointPenalty;

  function gait "Air time, clearance, swing error, slip and next two peak heights"
    input Real speed, footVelocityXY[4], footHeight[2], footFound[2];
    input Real airTime[2], contactTime[2], peakHeight[2];
    output Real result[6];
  protected
    Real peak, xySpeed, firstContact, active, inContact;
  algorithm
    active := if speed > 0.01 then 1.0 else 0.0;
    result := zeros(6);
    for i in 1:2 loop
      xySpeed := sqrt(footVelocityXY[2*i-1]^2 + footVelocityXY[2*i]^2);
      inContact := if footFound[i] > 0 then 1.0 else 0.0;
      firstContact := if contactTime[i] > 0 and contactTime[i] < 0.02000001 then 1.0 else 0.0;
      peak := peakHeight[i];
      if footFound[i] == 0 then
        // torch.maximum propagates NaN, unlike some native max instructions.
        peak := if not (abs(footHeight[i]) >= 0) then footHeight[i]
          else if footHeight[i] > peak then footHeight[i] else peak;
      end if;
      result[1] := result[1] + (if airTime[i] > 0.125 and airTime[i] < 0.300 then 1.0 else 0.0);
      result[2] := result[2] + abs(footHeight[i] - 0.02)*xySpeed;
      result[3] := result[3] + (peak/0.02 - 1)^2*firstContact;
      result[4] := result[4] + xySpeed^2*inContact;
      // The pinned swing-height term clears its peak on landing only.
      result[4+i] := if firstContact > 0 then 0.0 else peak;
    end for;
    for k in 1:4 loop
      result[k] := result[k]*active;
    end for;
  end gait;

  function head "Tracking, unweighted bias penalty, next four bias estimates"
    input Real q[15], command[4], previousBias[4], episodeLength, biasWeight;
    output Real result[6];
  protected
    Real err, measured, initialBias;
  algorithm
    result := zeros(6);
    for i in 1:4 loop
      // The pinned no-backlash model has a zero mask and joint 1 as the
      // placeholder in all four passive channels. A corrupt placeholder
      // invalidates the whole head term, including its bias state.
      measured := if finite(q[1]) then q[5+i] else q[1]*0.0;
      err := measured - home[5+i] - command[i];
      result[1] := result[1] + exp(-((err/0.5)^2));
      result[2+i] := previousBias[i];
      if biasWeight > 0 then
        initialBias := if episodeLength <= 1 then 0.0 else previousBias[i];
        result[2+i] := 0.98*initialBias + 0.02*err;
        result[2] := result[2] + abs(result[2+i]);
      end if;
    end for;
    result[1] := result[1]/4;
    result[2] := -(result[2]/4);
  end head;

  function actionWeight "Latest global reset drives the strict curriculum stages"
    input Real step;
    output Real weight;
  algorithm
    weight := if step > 1500*24 then -1.0 else if step > 1250*24 then -0.8
      else if step > 1000*24 then -0.6 else if step > 750*24 then -0.4
      else if step > 500*24 then -0.2 else -0.1;
  end actionWeight;

  function biasWeightAt
    input Real step;
    output Real weight;
  algorithm
    weight := if step > 1500*24 then 3.0 else if step > 1000*24 then 2.0
      else if step > 600*24 then 1.0 else 0.0;
  end biasWeightAt;

  function contribution "RewardManager sanitizes each contribution before accumulation"
    input Real raw, weight;
    output Real scaled;
  protected
    Real value;
  algorithm
    value := raw*weight*0.02;
    scaled := if finite(value) then value else 0.0;
  end contribution;

  function assess "One pre-reset decision, using the old commands and raw actions"
    input Real jointPosition[15], jointVelocity[15] "After integration on tick four";
    input Real action[15], previousAction[15] "Unscaled policy actions";
    input Real twist[3], headCommand[4], mouthCommand;
    input Real rootPosition[3], rootQuaternion[4] "Link pose before tick four integrates";
    input Real rootLinearWorld[3], rootAngularWorld[3] "Link velocity, world coordinates";
    input Real angularMomentum[3] "Trunk subtree sensor";
    input Real footVelocityXY[4] "World site velocities, left xy then right xy";
    input Real footHeight[2] "Last sensed foot_height_scan.heights";
    input Real footFound[2], airTime[2], contactTime[2] "After the last contact timer update";
    input Real footForce[6] "Ground contact force, left xyz then right xyz";
    input Real selfMatches "Self subtree contact sensor found count before reduction";
    input Real peakHeight[2], headBias[4] "Zero on allocation";
    input Real episodeLength "Lane age incremented before reward evaluation";
    input Real curriculumStep "Global common step at last reset of any lane before this decision";
    output Real outcome[28] "1 score, 2 terminated, 3 timeout, 4:5 peak, 6:9 EMA, 10:26 terms, 27 fell, 28 bad state";
  protected
    Real linear[3], angular[3], gravity[3], speed, feet[6], neck[6];
    Real actionRate, mouthError, biasWeight, score;
    Boolean fell, bad;
  algorithm
    linear := bodyVector(rootQuaternion,rootLinearWorld);
    angular := bodyVector(rootQuaternion,rootAngularWorld);
    gravity := bodyVector(rootQuaternion,{0,0,-1});
    speed := sqrt(twist[1]^2 + twist[2]^2) + abs(twist[3]);
    feet := gait(speed,footVelocityXY,footHeight,footFound,airTime,contactTime,peakHeight);
    biasWeight := biasWeightAt(curriculumStep);
    neck := head(jointPosition,headCommand,headBias,episodeLength,biasWeight);
    mouthError := jointPosition[10] - home[10] - mouthCommand;
    actionRate := 0;
    for i in 1:15 loop
      actionRate := actionRate + (action[i] - previousAction[i])^2;
    end for;

    // Keep the manager's registration and accumulation order. Zero-weight
    // body_pose_tracking is skipped even though the policy observes its command.
    outcome[10] := contribution(exp(-((twist[1]-linear[1])^2
      + (twist[2]-linear[2])^2 + linear[3]^2)/0.1),2);
    outcome[11] := contribution(exp(-((twist[3]-angular[3])^2
      + (angular[1]^2 + angular[2]^2))/0.5),2);
    outcome[12] := contribution(exp(-(gravity[1]^2 + gravity[2]^2)/0.05),2);
    outcome[13] := contribution(poseScore(jointPosition,speed),1);
    outcome[14] := contribution(rootAngularWorld[1]^2 + rootAngularWorld[2]^2,-0.05);
    outcome[15] := contribution(angularMomentum[1]^2 + angularMomentum[2]^2
      + angularMomentum[3]^2,-0.02);
    outcome[16] := contribution(jointPenalty(jointPosition),-1);
    outcome[17] := contribution(actionRate,actionWeight(curriculumStep));
    outcome[18] := contribution(feet[1],3);
    outcome[19] := contribution(feet[2],-2);
    outcome[20] := contribution(feet[3],-0.25);
    outcome[21] := contribution(feet[4],-0.1);
    outcome[22] := contribution(selfMatches,-1);
    outcome[23] := contribution(0.5*exp(-((mouthError/0.15)^2))
      + 0.5*exp(-((mouthError/0.035)^2)),1);
    outcome[24] := contribution(neck[1],2);
    outcome[25] := 0.0;
    outcome[26] := contribution(neck[2],biasWeight);
    score := 0;
    for k in 10:26 loop
      score := score + outcome[k];
    end for;

    // Out-of-domain acos is NaN in PyTorch and fails the fall comparison.
    // The flat infinite plane has no terrain-boundary truncation.
    fell := if abs(gravity[3]) <= 1 then abs(acos(-gravity[3])) > 1.2217304763960306 else false;
    bad := stateIsBad(jointPosition,jointVelocity,rootPosition,rootQuaternion,
      rootLinearWorld,rootAngularWorld,footForce);
    outcome[1] := score;
    outcome[2] := if fell or bad then 1.0 else 0.0;
    outcome[3] := if episodeLength >= 1000 then 1.0 else 0.0;
    for i in 1:2 loop
      outcome[3+i] := feet[4+i];
    end for;
    for i in 1:4 loop
      outcome[5+i] := neck[2+i];
    end for;
    outcome[27] := if fell then 1.0 else 0.0;
    outcome[28] := if bad then 1.0 else 0.0;
  end assess;

  input Real previousTimers[4] = zeros(4), physicsTime = 0.005, previousTime = 0;
  input Real jointPosition[15] = home, jointVelocity[15] = zeros(15);
  input Real action[15] = zeros(15), previousAction[15] = zeros(15);
  input Real twist[3] = zeros(3), headCommand[4] = zeros(4), mouthCommand = 0;
  input Real rootPosition[3] = zeros(3), rootQuaternion[4] = {1,0,0,0};
  input Real rootLinearWorld[3] = zeros(3), rootAngularWorld[3] = zeros(3);
  input Real angularMomentum[3] = zeros(3), footVelocityXY[4] = zeros(4);
  input Real footHeight[2] = zeros(2), footFound[2] = zeros(2);
  input Real airTime[2] = zeros(2), contactTime[2] = zeros(2);
  input Real footForce[6] = zeros(6), selfMatches = 0;
  input Real peakHeight[2] = zeros(2), headBias[4] = zeros(4);
  input Real episodeLength = 1, curriculumStep = 0;
  input Real points[8,14] = zeros(8,14), properties[2,14] = zeros(2,14);
  input Real edges[32] = zeros(32), spatial[21,26] = zeros(21,26), velocity[21] = zeros(21);
  input Real bodyMass = 1, inertia[3] = ones(3), links[5,21] = zeros(5,21);
  input Real mass[5] = ones(5), subtreeMass[5] = ones(5), trunkMass = 1;
  input Real branchMomentum[3] = zeros(3), trunkCenter[3] = zeros(3);
  input Integer body = 2, side = 1, siteOrder = 1 "Warp 3.8.1 frame-product contraction order";
  output Real tick[5] = tickTimers(previousTimers,footFound,previousTime);
  output Integer counts[2] = groundCounts(points);
  output Real wrench[6] = groundForce(points,properties,edges);
  output Real data[21] = linkMotion(spatial,velocity,bodyMass,inertia,body);
  output Real chain[6,3] = chainLinear(links,subtreeMass);
  output Real linear[3] = trunkLinear(data,branchMomentum,branchMomentum,branchMomentum,trunkMass);
  output Real branch[2,3] = chainAngular(links,chain,mass,subtreeMass,trunkCenter,linear);
  output Real momentum[3] = trunkAngular(data,linear,bodyMass,branch,branch,branch);
  input Real localPosition[3] = zeros(3), localOrientation[4] = {1,0,0,0};
  input Real acceleration[21] = zeros(21), gravityWorld[3] = {0,0,-9.81};
  output Real site[3] = Frames.transformPoint(rootPosition,rootQuaternion,localPosition);
  output Real orientation[4] = Frames.frameProduct(rootQuaternion,localOrientation,siteOrder);
  output Real rotation[3,3] = Frames.rotationMatrix(orientation);
  output Real imu[9] = imuSignals(data,spatial,velocity,acceleration,gravityWorld,site,rotation);
  output Real root[18] = rootSignals(data,rootPosition,rootQuaternion);
  output Real sole[3] = soleSignals(data,rootPosition,rootQuaternion,trunkCenter,side);
  output Real timers[4], outcome[28];
equation
  timers = contactTimers(previousTimers,footFound,physicsTime,previousTime);
  outcome = assess(jointPosition,jointVelocity,action,previousAction,twist,headCommand,
    mouthCommand,rootPosition,rootQuaternion,rootLinearWorld,rootAngularWorld,
    angularMomentum,footVelocityXY,footHeight,footFound,airTime,contactTime,
    footForce,selfMatches,peakHeight,headBias,episodeLength,curriculumStep);
end PollenReward;
