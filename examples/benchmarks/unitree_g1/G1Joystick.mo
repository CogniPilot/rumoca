// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted to Modelica from the NablaPO joystick task and termination penalty.
// Copyright 2026 The NablaPO Authors. See the repository NOTICE.
model G1Joystick "Walking objective at the boundary of the 50 Hz policy and the physical plant"
  import D = RumPakStd.Entities.UnitreeG1.Data;
  import cross3 = Rumoca.MultiBodyLie.RootFrame.vectorProduct;

  constant Real height = 0.7570215778091745 "Root z with the lowest sole point on the floor";
  constant Real ankle = 0.035323548214762676 "Ankle z at the same pose";
  constant Real neutral[29] = {-0.312,0,0,0.669,-0.363,0,-0.312,0,0,0.669,-0.363,0,
    0,0,0,0.2,0.2,0,0.6,0,0,0,0.2,-0.2,0,0.6,0,0,0};
  constant Real weights[23] = {1.5,0.5,0.75,0.25,0.5,0.25,0.5,0.5,-1,-20,-1,-2,1,0.5,
    -100,-2,-0.8,-1,-0.4,-2,-2,-0.1,-2};

  // The reward differentiates the homogeneous quaternion action, including
  // radial perturbations before the state-normalization pullback.
  // Adapted from MJX math.rotate, Copyright 2023 DeepMind Technologies Limited.
  function rotate
    input Real q[4], v[3];
    output Real r[3];
  protected
    Real u[3];
  algorithm
    u := q[2:4];
    r := 2*((u*v)*u)+(q[1]*q[1]-u*u)*v+2*q[1]*cross3(u,v);
  end rotate;

  function logistic
    input Real x;
    output Real value;
  protected
    Real a;
  algorithm
    a := exp(-abs(x));
    value := if x >= 0 then 1/(1+a) else a/(1+a);
  end logistic;

  function tableValue "Linearly interpolate and hold both ends"
    input Real x;
    input Real knots[:], values[size(knots,1)];
    output Real y;
  algorithm
    y := values[1];
    for i in 2:size(knots,1) loop
      if x > knots[i-1] then
        y := values[i-1] + (values[i] - values[i-1])*
          min(1.0, (x - knots[i-1])/(knots[i] - knots[i-1]));
      end if;
    end for;
  end tableValue;

  function clockFeatures "Command, gait multipliers, phase, command age and arm ramp"
    input Real c[9];
    output Real t[18] "Goal, walk and steady masks, two stance and two swing targets, lift, clearance, stride and arm ramp";
  protected
    Real speed, lateral, yawRate, freq, lift, support, beta, stride, walking, angle;
    Real phase, distance, middle, progress;
  algorithm
    lateral := sqrt(c[1]^2 + c[2]^2);
    yawRate := abs(c[3]);
    speed := lateral + 0.25*yawRate;
    freq := min(2.6,max(1.3,c[4]*tableValue(speed,{0.05,0.25,0.35,0.72,1.1},{1.95,1.95,1.8,1.75,2.05})));
    lift := min(0.15,max(0.025,c[5]*tableValue(speed,{0.05,0.15,0.25,0.35,0.5},{0.025,0.03,0.06,0.085,0.10})));
    support := min(0.4,max(0.02,c[6]*tableValue(speed,{0.1,0.3,0.5,0.8},{0.22,0.18,0.12,0.05})));
    beta := 0.5*(1 + support);
    stride := 2/freq;
    walking := if abs(c[1])+abs(c[2])+yawRate > 1e-6 then 1.0 else 0.0;
    angle := 6.283185307179586*c[7];
    t[1:8] := {c[1],2*c[2],c[3],walking*sin(angle),walking*cos(angle),
      walking*(freq-1.9)/0.3,walking*(lift-0.07)/0.03,walking*(support-0.15)/0.1};
    t[9] := walking;
    t[10] := if c[8]*0.02 >= stride then walking else 0.0;
    middle := 0.5*beta;
    for i in 1:2 loop
      phase := c[7]+0.5*(i-1);
      phase := if phase >= 1.0 then phase-1 else phase;
      distance := abs(phase-middle);
      t[10+i] := logistic((middle-min(distance,1-distance))/0.03);
      progress := min(1.0,max(0.0,(phase-beta)/(1-beta)));
      t[12+i] := lift*sin(3.141592653589793*progress);
    end for;
    t[15:18] := {lift,min(1.0,lateral/0.3+yawRate/0.6),stride,c[9]};
  end clockFeatures;

  function armReference "Frozen targets in the pullback of the walking objective"
    input Real q[36], v[35];
    output Real target[2];
  algorithm
    target := {-0.7*(q[8]-q[14]),0.5*(q[23]-q[30])-0.03*(v[22]-v[29])};
  end armReference;

  function command "Actuation delay, PD gain randomization and motor limits"
    input Real position[29], previous[29], action[29], gain[29], delay;
    output Real control[29];
  protected
    Real applied, clipped, scale;
  algorithm
    for i in 1:29 loop
      applied := if delay > 0 then previous[i] else action[i];
      scale := 0.25*D.effortLimit[i]/D.kp[i];
      clipped := min(D.controlRange[i,2],max(D.controlRange[i,1],neutral[i]+scale*applied));
      control[i] := min(D.controlRange[i,2],max(D.controlRange[i,1],
        position[i]+gain[i]*(clipped-position[i])));
    end for;
  end command;

  function headingInverse "Inverse yaw quaternion in scalar-first order"
    input Real q[4];
    output Real heading[4];
  protected
    Real halfYaw;
  algorithm
    halfYaw := 0.5*atan2(2*(q[1]*q[4]+q[2]*q[3]),1-2*(q[3]^2+q[4]^2));
    heading := {cos(halfYaw),0,0,-sin(halfYaw)};
  end headingInverse;

  function down
    input Real q[4];
    output Real g[3];
  algorithm
    g := rotate({q[1],-q[2],-q[3],-q[4]},{0.0,0.0,-1.0});
  end down;

  function tracking "Planar velocity, yaw, gravity, and height"
    input Real velocity[3], yawSpeed, torso[4], z, avg[2], cmd[3], steady;
    output Real terms[6];
  protected
    Real ev, ew, fine, sw, sv, g[3];
  algorithm
    ev := (velocity[1]-cmd[1])^2 + (velocity[2]-cmd[2])^2;
    ew := (yawSpeed-cmd[3])^2;
    fine := if steady > 0 then (avg[1]-cmd[1])^2 + (avg[2]-cmd[2])^2 else ev;
    sv := min(0.03+0.25*sqrt(cmd[1]^2+cmd[2]^2),0.08);
    sw := min(0.05+0.25*abs(cmd[3]),0.1);
    g := down(torso);
    terms := {exp(-ev/0.0625),exp(-fine/(sv*sv)),exp(-ew/0.09),exp(-ew/(sw*sw)),
      exp(-(g[1]^2+g[2]^2)/0.0225),exp(-((z-height)^2)/0.0064)};
  end tracking;

  function proprioception
    input Real q[36], v[35], action[29], bias[29];
    output Real frame[93];
  algorithm
    frame := cat(1,q[8:36]-neutral+bias,0.2*v[7:35],0.5*v[4:6],down(q[4:7]),action);
  end proprioception;

  function criticFrame "Privileged state includes noiseless sensors and the episode parameters"
    input Real q[36], v[35], action[29], p[72], goal[8], velocity[3], avg[2];
    output Real obs[170];
  algorithm
    obs := cat(1,proprioception(q,v,action,p[2:30]),goal,{q[3]-height},velocity,
      {(p[1]-0.75)/0.45},100*p[2:30],20*p[31:33],5*(p[34:62]-ones(29)),{p[63]},avg);
  end criticFrame;

  function hazard "Running penalty and hard episode boundary"
    input Real root[7], v[35];
    output Real pair[2];
  protected
    Real dz, tilt, g[3], bad;
  algorithm
    dz := abs(root[3]-height);
    g := down(root[4:7]);
    tilt := abs(g[3]+1.0);
    bad := if dz > 0.25 or tilt > 0.8 then 1.0 else 0.0;
    for i in 1:35 loop
      bad := if abs(v[i]) > 100 then 1.0 else bad;
    end for;
    pair := {-0.04*((max(0.0,dz-0.08)/0.17)^2 + (max(0.0,tilt-0.1)/0.7)^2),bad};
  end hazard;


  function jointScores "Pose, torque margin, action rate and soft limits"
    input Real position[29], velocity[29], previous[29], action[29], gain[29], walking;
    output Real terms[5];
  protected
    Real leg, upper, error2, effort, rate, margin, center, halfRange, torque, control[29], width;
  algorithm
    leg := 0;
    upper := 0;
    effort := 0;
    rate := 0;
    margin := 0;
    // These are the torques of the resulting state, whose last action is already current.
    control := command(position,action,action,gain,0.0);
    for i in 1:29 loop
      error2 := (position[i]-neutral[i])^2;
      leg := leg + (if i <= 12 then error2 else 0.0);
      upper := upper + (if i > 12 then error2 else 0.0);
      torque := D.kp[i]*(control[i]-position[i])-D.kd[i]*velocity[i];
      effort := effort + max(0.0,abs(torque)/D.effortLimit[i]-0.8)^2;
      rate := rate + (action[i]-previous[i])^2;
      center := 0.5*(D.jointRange[i,1]+D.jointRange[i,2]);
      halfRange := 0.45*(D.jointRange[i,2]-D.jointRange[i,1]);
      margin := margin + max(0.0,position[i]-(center+halfRange)) + max(0.0,(center-halfRange)-position[i]);
    end for;
    width := if walking > 0 then 0.5 else 0.15;
    terms := {(1-walking)*exp(-upper/(17*0.0625)),exp(-leg/(12*width^2)),effort,rate,margin};
  end jointScores;


  function bodyVelocity "Translate the spatial velocity at the subtree center to the body"
    input Real position[3], spatial[6], center[3];
    output Real velocity[3];
  algorithm
    velocity := spatial[4:6] - cross3(position-center,spatial[1:3]);
  end bodyVelocity;

  function soleHeight "Least height of all fourteen cap centers less sole radius"
    input Real z, rotation[4];
    input Integer first;
    output Real lowest;
  protected
    Real a[3], b[3], elevations[14];
  algorithm
    for i in 0:6 loop
      a := rotate(rotation,D.endpointA[first+i,:]);
      b := rotate(rotation,D.endpointB[first+i,:]);
      elevations[2*i+1] := z+a[3]-D.radius[first+i];
      elevations[2*i+2] := z+b[3]-D.radius[first+i];
    end for;
    lowest := min(elevations);
  end soleHeight;

  function foot "Soft floor contact, speed, clearance, impact, stance and swing"
    input Real position[3], rotation[4], spatial[6], center[3];
    input Integer first;
    input Real lift, stance, swing;
    output Real terms[6];
  protected
    Real h, c, velocity[3], speed2;
  algorithm
    velocity := bodyVelocity(position,spatial,center);
    speed2 := velocity[1]^2+velocity[2]^2;
    h := position[3]-ankle;
    c := logistic((0.01-soleHeight(position[3],rotation,first))/0.003);
    terms := {c,c*speed2,max(0.0,lift-h)^2*sqrt(speed2+1e-6),
      logistic((0.04-h)/0.01)*max(0.0,-velocity[3])^2,
      stance*c+(1-stance)*(1-c),(1-stance)*exp(-((h-swing)^2)/0.0004)};
  end foot;

  function footScores
    input Real left[3], right[3], leftQuat[4], rightQuat[4], leftTwist[6], rightTwist[6];
    input Real center[3], gait[18], heading[4];
    output Real terms[7];
  protected
    Real a[6], b[6], separation[3];
  algorithm
    a := foot(left,leftQuat,leftTwist,center,6,gait[15],gait[11],gait[13]);
    b := foot(right,rightQuat,rightTwist,center,17,gait[15],gait[12],gait[14]);
    separation := rotate(heading,left-right);
    terms := {a[2]+b[2],gait[9]*gait[16]*(a[3]+b[3]),(1-a[1])*(1-b[1]),a[4]+b[4],
      0.5*gait[9]*(a[5]+b[5]),0.5*gait[9]*(a[6]+b[6]),max(0.0,0.13-separation[2])^2};
  end footScores;


  function swingScores "Reach envelope, net hand motion, shoulder and elbow coordination"
    input Real q[36], xp[93], cv[186], center[3], heading[4], target[2], walking;
    output Real terms[4];
  protected
    Real pelvis[3], left[3], right[3], leftReach[3], rightReach[3];
    Real base[3], leftSpeed[3], rightSpeed[3], shoulder, elbow, meanAngle;
  algorithm
    pelvis := xp[4:6];
    left := xp[70:72];
    right := xp[91:93];
    leftReach := rotate(heading,left-pelvis);
    rightReach := rotate(heading,right-pelvis);
    base := bodyVelocity(pelvis,cv[7:12],center);
    leftSpeed := rotate(heading,bodyVelocity(left,cv[139:144],center)-base);
    rightSpeed := rotate(heading,bodyVelocity(right,cv[181:186],center)-base);
    shoulder := q[23]-q[30];
    elbow := q[26]-q[33];
    meanAngle := 0.5*(q[26]+q[33]);
    terms[1] := (max(0.0,leftReach[2]-0.26)/0.1)^2+(max(0.0,-rightReach[2]-0.26)/0.1)^2;
    terms[2] := walking*(0.5*(leftSpeed[2]+rightSpeed[2]))^2;
    terms[3] := walking*(1-exp(-((shoulder-target[1])/0.5)^2));
    terms[4] := 0.5*walking*((1-exp(-((elbow-target[2])/0.5)^2))+(1-exp(-((meanAngle-0.68)/0.3)^2)));
  end swingScores;


  function worldSegment "Two cap centers and radius of a link in world axes"
    input Real position[93], orientation[124];
    input Integer id;
    output Real segment[7];
  protected
    Integer body;
    Real p[3], q[4];
  algorithm
    body := D.body[id];
    for k in 1:3 loop
      p[k] := position[3*body+k];
    end for;
    for k in 1:4 loop
      q[k] := orientation[4*body+k];
    end for;
    segment := cat(1,p+rotate(q,D.endpointB[id,:]),p+rotate(q,D.endpointA[id,:]),{D.radius[id]});
  end worldSegment;

  function clearance "Squared intrusion into the surface safety margin, Ericson (2005), section 5.1.9"
    input Real arm[7], trunk[7];
    output Real loss;
  protected
    Real d1[3], d2[3], r[3], delta[3], a, b, c, e, f, s, t, gap;
  algorithm
    d1 := arm[4:6]-arm[1:3];
    d2 := trunk[4:6]-trunk[1:3];
    r := arm[1:3]-trunk[1:3];
    a := d1*d1+1e-9;
    e := d2*d2+1e-9;
    f := d2*r;
    c := d1*r;
    b := d1*d2;
    s := min(1.0,max(0.0,(b*f-c*e)/max(a*e-b*b,1e-6*a*e)));
    t := (b*s+f)/e;
    s := if t < 0 or e < 1e-8 then min(1.0,max(0.0,-c/a))
      else if t > 1 then min(1.0,max(0.0,(b-c)/a)) else s;
    t := min(1.0,max(0.0,t));
    delta := arm[1:3]+d1*s-trunk[1:3]-d2*t;
    gap := sqrt(delta*delta+1e-10)-(arm[7]+trunk[7]);
    loss := min(2.0,max(0.0,(0.04-gap)/0.04))^2;
  end clearance;

  function armScores "Elbows, wrists and hands against pelvis, hips and thighs"
    input Real xp[93], xq[124];
    output Real loss;
  protected
    constant Integer arm[6]={27,28,29,31,32,33}, trunk[5]={1,2,13,3,14};
    Real links[6,7], core[5,7];
  algorithm
    for i in 1:6 loop
      links[i,:] := worldSegment(xp,xq,arm[i]);
    end for;
    for j in 1:5 loop
      core[j,:] := worldSegment(xp,xq,trunk[j]);
    end for;
    loss := 0;
    for i in 1:6 loop
      for j in 1:5 loop
        loss := loss + clearance(links[i,:],core[j,:]);
      end for;
    end for;
  end armScores;

  function evaluate "The local Jacobian holds the gait schedule and arm targets fixed"
    input Real x[627] "q, v, body xyz, quaternion, spatial velocity, COM, stride velocity, previous and current actions";
    input Real p[72] "Friction, encoders, COM offset, motor gains, action delay and clock inputs";
    input Real gait[18], reference[2];
    output Real y[225] "Weighted rewards, penalty, return, termination, critic input and controls";
  protected
    Real q[36], v[35], previous[29], action[29], avg[2], heading[4], velocity[3], angular[3];
    Real terms[23], warning[2], total, limits[5];
  algorithm
    q := x[1:36];
    v := x[37:71];
    avg := x[568:569];
    previous := x[570:598];
    action := x[599:627];
    heading := headingInverse(q[4:7]);
    velocity := rotate(heading,v[1:3]);
    angular := rotate(q[4:7],v[4:6]);
    terms[1:6] := tracking(velocity,angular[3],x[229:232],q[3],avg,p[64:66],gait[10]);
    limits := jointScores(q[8:36],v[7:35],previous,action,p[34:62],gait[9]);
    terms[7:8] := limits[1:2];
    terms[21:23] := limits[3:5];
    terms[9:15] := footScores(x[93:95],x[111:113],x[193:196],x[217:220],x[331:336],x[367:372],x[478:480],gait,heading);
    terms[17:20] := gait[18]*swingScores(q,x[72:164],x[289:474],x[478:480],heading,reference,gait[9]);
    terms[16] := armScores(x[72:164],x[165:288]);
    warning := hazard(q[1:7],v);
    total := 0;
    for i in 1:23 loop
      y[i] := (0.02*weights[i])*terms[i];
      total := total+y[i];
    end for;
    y[24:26] := {warning[1],total+warning[1],warning[2]};
    y[27:196] := criticFrame(q,v,action,p,gait[1:8],velocity,avg);
    y[197:225] := command(q[8:36],previous,action,p[34:62],p[63]);
  end evaluate;

  input Real features[627]=zeros(627), context[72]=zeros(72);
  output Real targets[2], clockState[18], values[225];
protected
  Clock tick = Clock(1,50);
equation
  when tick then
    clockState = clockFeatures(sample(context[64:72]));
    targets = armReference(sample(features[1:36]),sample(features[37:71]));
    values = evaluate(sample(features),sample(context),clockState,targets);
  end when;
end G1Joystick;
