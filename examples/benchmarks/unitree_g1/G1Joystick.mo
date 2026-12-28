// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted to Modelica from the NablaPO joystick task and termination penalty.
// Copyright 2026 The NablaPO Authors. See the repository NOTICE.
model G1Joystick "Walking objective at the boundary of the 50 Hz policy and the physical plant"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import D = RumPakStd.Entities.UnitreeG1.Data;

  constant Real height = 0.7570215778091745 "Root z with the lowest sole point on the floor";
  constant Real ankle = 0.035323548214762676 "Ankle z at the same pose";
  constant Real neutral[29] = {-0.312,0,0,0.669,-0.363,0,-0.312,0,0,0.669,-0.363,0,
    0,0,0,0.2,0.2,0,0.6,0,0,0,0.2,-0.2,0,0.6,0,0,0};
  // The checkpoint's fixed action normalization is computed in binary64 as
  // 0.25 * D.effortLimit ./ D.kp, then rounded once to the policy precision.
  // Keep these values fixed during domain randomization of the physical gains.
  constant Real actionScale[29] = {
    0.5475464630309466, 0.35066146635877904, 0.5475464630309466, 0.35066146635877904,
    0.43857731389829635, 0.43857731389829635, 0.5475464630309466, 0.35066146635877904,
    0.5475464630309466, 0.35066146635877904, 0.43857731389829635, 0.43857731389829635,
    0.5475464630309466, 0.43857731389829635, 0.43857731389829635, 0.43857731389829635,
    0.43857731389829635, 0.43857731389829635, 0.43857731389829635, 0.43857731389829635,
    0.07450087032524835, 0.07450087032524835, 0.43857731389829635, 0.43857731389829635,
    0.43857731389829635, 0.43857731389829635, 0.43857731389829635, 0.07450087032524835,
    0.07450087032524835};
  // Integrate each coefficient over one 20 ms control interval before conversion to Real32.
  constant Real integratedWeights[23] = {0.03,0.01,0.015,0.005,0.01,0.005,0.01,0.01,
    -0.02,-0.4,-0.02,-0.04,0.02,0.01,-2,-0.04,-0.016,-0.02,-0.008,-0.04,-0.04,-0.002,-0.04};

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
    r := 2*((u*v)*u)+(q[1]*q[1]-u*u)*v+2*q[1]*cross(u,v);
  end rotate;

  function geometryVector "Constant point columns use a fused inner product in coordinate order"
    input Real q[4], v[3];
    output Real r[3];
  protected
    Real u[3], projection;
  algorithm
    u := q[2:4];
    projection := fma(u[3],v[3],fma(u[2],v[2],u[1]*v[1]));
    r := 2*(projection*u)+(q[1]*q[1]-u*u)*v+2*q[1]*cross(u,v);
  end geometryVector;

  function logistic "Use the reciprocal form on the finite range of the exponential"
    input Real x;
    output Real value;
  algorithm
    value := if x < -80 then exp(x) else 1/(1+exp(-x));
  end logistic;

  function tableValue "Linearly interpolate and hold both ends"
    input Real x;
    input Real knots[:], values[size(knots,1)];
    output Real y;
  protected
    Integer upper;
    Real fraction;
  algorithm
    // Resolve the interval before dividing. Folding each segment's reciprocal
    // separately changes FP32 cadence at the critic's BF16 rounding boundary.
    upper := 2;
    for i in 2:(size(knots,1)-1) loop
      if x >= knots[i] then
        upper := i + 1;
      end if;
    end for;
    if x <= knots[1] then
      y := values[1];
    elseif x >= knots[size(knots,1)] then
      y := values[size(knots,1)];
    else
      fraction := (x - knots[upper-1])/(knots[upper] - knots[upper-1]);
      y := values[upper-1] + fraction*(values[upper] - values[upper-1]);
    end if;
  end tableValue;

  function gaitMotion "Planar and angular speeds, gait speed, cadence and walking mask"
    input Real c[9];
    output Real motion[5];
  protected
    Real lateral, yawRate, speed, freq, walking;
  algorithm
    lateral := sqrt(c[1]^2 + c[2]^2);
    yawRate := abs(c[3]);
    speed := lateral + 0.25*yawRate;
    freq := min(2.6,max(1.3,c[4]*tableValue(speed,{0.05,0.25,0.35,0.72,1.1},{1.95,1.95,1.8,1.75,2.05})));
    walking := if abs(c[1])+abs(c[2])+yawRate > 1e-6 then 1.0 else 0.0;
    motion := {lateral,yawRate,speed,freq,walking};
  end gaitMotion;

  function clockFeatures "Command, gait multipliers, phase, command age and arm ramp"
    input Real c[9];
    output Real t[18] "Goal, walk and steady masks, two stance and two swing targets, lift, clearance, stride and arm ramp";
  protected
    Real motion[5], speed, lateral, yawRate, freq, lift, support, beta, stride, walking, angle;
    Real phase, distance, middle, progress;
  algorithm
    motion := gaitMotion(c);
    lateral := motion[1];
    yawRate := motion[2];
    speed := motion[3];
    freq := motion[4];
    lift := min(0.15,max(0.025,c[5]*tableValue(speed,{0.05,0.15,0.25,0.35,0.5},{0.025,0.03,0.06,0.085,0.10})));
    support := min(0.4,max(0.02,c[6]*tableValue(speed,{0.1,0.3,0.5,0.8},{0.22,0.18,0.12,0.05})));
    beta := 0.5*(1 + support);
    stride := 2/freq;
    walking := motion[5];
    angle := 6.283185307179586*c[7];
    t[1:8] := {c[1],2*c[2],c[3],walking*sin(angle),walking*cos(angle),
      walking*(freq-1.9)*(1/0.3),walking*(lift-0.07)*(1/0.03),walking*(support-0.15)*(1/0.1)};
    t[9] := walking;
    t[10] := if c[8]*0.02 >= stride then walking else 0.0;
    middle := 0.5*beta;
    for i in 1:2 loop
      phase := c[7]+0.5*(i-1);
      phase := if phase >= 1.0 then phase-1 else phase;
      distance := abs(phase-middle);
      t[10+i] := logistic((middle-min(distance,1-distance))*(1/0.03));
      progress := min(1.0,max(0.0,(phase-beta)/(1-beta)));
      t[12+i] := lift*sin(3.141592653589793*progress);
    end for;
    t[15:18] := {lift,min(1.0,lateral*(1/0.3)+yawRate*(1/0.6)),stride,c[9]};
  end clockFeatures;

  function localFrame "Arm targets and the two sole and impact linearization points"
    input Real x[627];
    output Real target[6];
  protected
    Real q[36],v[35];
  algorithm
    q := x[1:36];
    v := x[37:71];
    target := {-0.7*(q[8]-q[14]),0.5*(q[23]-q[30])-0.03*(v[22]-v[29]),
      (0.01-soleHeight(x[95],x[193:196],6))*(1/0.003),(0.04-(x[95]-ankle))*100,
      (0.01-soleHeight(x[113],x[217:220],17))*(1/0.003),(0.04-(x[113]-ankle))*100};
  end localFrame;

  function localLogistic "First-order jet of sigma at the current contact sample"
    input Real x, at;
    output Real result;
  protected
    Real y;
  algorithm
    y := logistic(at);
    result := y + (x-at)*(y*(1-y));
  end localLogistic;

  function command "Actuation delay, PD gain randomization and motor limits"
    input Real position[29], previous[29], action[29], gain[29], delay;
    output Real control[29];
  protected
    Real applied, clipped;
  algorithm
    for i in 1:29 loop
      applied := if delay > 0 then previous[i] else action[i];
      clipped := min(D.controlRange[i,2],max(D.controlRange[i,1],neutral[i]+actionScale[i]*applied));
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
    terms := {exp(-ev*(1/0.0625)),exp(-fine/(sv*sv)),exp(-ew*(1/0.09)),exp(-ew/(sw*sw)),
      exp(-(g[1]^2+g[2]^2)*(1/0.0225)),exp(-((z-height)^2)*(1/0.0064))};
  end tracking;

  function proprioception
    input Real q[36], v[35], action[29], bias[29];
    output Real frame[93];
  algorithm
    frame := cat(1,q[8:36]-neutral+bias,0.2*v[7:35],0.5*v[4:6],down(q[4:7]),action);
  end proprioception;

  function criticFrame "Privileged state includes noiseless sensors and the episode parameters"
    input Real q[36], v[35], action[29], p[72], goal[8], avg[2];
    output Real obs[170];
  algorithm
    obs := cat(1,proprioception(q,v,action,p[2:30]),goal,{q[3]-height},rotate(headingInverse(q[4:7]),v[1:3]),
      {(p[1]-0.75)*(1/0.45)},100*p[2:30],20*p[31:33],5*(p[34:62]-ones(29)),{p[63]},avg);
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
    pair := {-0.04*((max(0.0,dz-0.08)*(1/0.17))^2 + (max(0.0,tilt-0.1)*(1/0.7))^2),bad};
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
    terms := {(1-walking)*exp(-upper*(1/17)*16),exp(-leg*(1/12)/(width^2)),effort,rate,margin};
  end jointScores;


  function bodyVelocity "Translate the spatial velocity at the subtree center to the body"
    input Real position[3], spatial[6], center[3];
    output Real velocity[3];
  algorithm
    velocity := spatial[4:6] - cross(position-center,spatial[1:3]);
  end bodyVelocity;

  function symmetricMinimum "Distribute the derivative equally across tied minima, as in JAX"
    input Real x[:];
    output Real y;
  protected
    Real winning, total, count;
  algorithm
    winning := min(x);
    total := 0;
    count := 0;
    for i in 1:size(x,1) loop
      total := total + (if x[i] == winning then x[i] else 0.0);
      count := count + (if x[i] == winning then 1.0 else 0.0);
    end for;
    y := total/count;
  end symmetricMinimum;

  function soleHeight "Least height of all fourteen cap centers less sole radius"
    input Real z, rotation[4];
    input Integer first;
    output Real lowest;
  protected
    Real a[3], b[3], elevations[14];
  algorithm
    for i in 0:6 loop
      a := geometryVector(rotation,D.endpointA[first+i,:]);
      b := geometryVector(rotation,D.endpointB[first+i,:]);
      elevations[2*i+1] := z+a[3]-D.radius[first+i];
      elevations[2*i+2] := z+b[3]-D.radius[first+i];
    end for;
    lowest := symmetricMinimum(elevations);
  end soleHeight;

  function foot "Soft floor contact, speed, clearance, impact, stance and swing"
    input Real position[3], rotation[4], spatial[6], center[3];
    input Integer first;
    input Real lift, stance, swing, at[2];
    output Real terms[6];
  protected
    Real h, c, velocity[3], speed2;
  algorithm
    velocity := bodyVelocity(position,spatial,center);
    speed2 := velocity[1]^2+velocity[2]^2;
    h := position[3]-ankle;
    c := localLogistic((0.01-soleHeight(position[3],rotation,first))*(1/0.003),at[1]);
    terms := {c,c*speed2,max(0.0,lift-h)^2*sqrt(speed2+1e-6),
      localLogistic((0.04-h)*100,at[2])*max(0.0,-velocity[3])^2,
      stance*c+(1-stance)*(1-c),(1-stance)*exp(-((h-swing)^2)*(1/0.0004))};
  end foot;

  function footScores
    input Real left[3], right[3], leftQuat[4], rightQuat[4], leftTwist[6], rightTwist[6];
    input Real center[3], gait[18], heading[4], at[4];
    output Real terms[7];
  protected
    Real a[6], b[6], separation[3];
  algorithm
    a := foot(left,leftQuat,leftTwist,center,6,gait[15],gait[11],gait[13],at[1:2]);
    b := foot(right,rightQuat,rightTwist,center,17,gait[15],gait[12],gait[14],at[3:4]);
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
    terms[1] := (max(0.0,leftReach[2]-0.26)*(1/0.1))^2+(max(0.0,-rightReach[2]-0.26)*(1/0.1))^2;
    terms[2] := walking*(0.5*(leftSpeed[2]+rightSpeed[2]))^2;
    terms[3] := walking*(1-exp(-((shoulder-target[1])*(1/0.5))^2));
    terms[4] := 0.5*walking*((1-exp(-((elbow-target[2])*(1/0.5))^2))+(1-exp(-((meanAngle-0.68)*(1/0.3))^2)));
  end swingScores;


  function crossPair "Cross both endpoints with the same axis"
    input Real u[3], a[3], b[3];
    output Real result[6];
  protected
    Real dx[2], dy[2], dz[2];
  algorithm
    dx := u[2]*{a[3],b[3]} - u[3]*{a[2],b[2]};
    dy := u[3]*{a[1],b[1]} - u[1]*{a[3],b[3]};
    dz := u[1]*{a[2],b[2]} - u[2]*{a[1],b[1]};
    result := {dx[1],dy[1],dz[1],dx[2],dy[2],dz[2]};
  end crossPair;

  function axialPair "Project both offsets onto the common rotation axis"
    input Real u[3], left, right;
    output Real result[6];
  algorithm
    result := cat(1,left*u,right*u);
  end axialPair;

  function geometryFrame "Position and quaternion of the link carrying a collision shape"
    input Real position[93], orientation[124];
    input Integer id;
    output Real pose[7];
  protected
    Integer body;
  algorithm
    body := D.body[id];
    for k in 1:3 loop
      pose[k] := position[3*body+k];
    end for;
    for k in 1:4 loop
      pose[3+k] := orientation[4*body+k];
    end for;
  end geometryFrame;

  function worldSegment "Two cap centers of a link in world axes"
    input Real pose[7];
    input Integer id;
    output Real segment[6];
  protected
    Real p[3], q[4], u[3], a[3], b[3], along[6], radial[6], around[6], spin;
  algorithm
    p := pose[1:3];
    q := pose[4:7];
    u := q[2:4];
    a := D.endpointB[id,:];
    b := D.endpointA[id,:];
    along := axialPair(u,fma(u[3],a[3],fma(u[2],a[2],u[1]*a[1])),
      fma(u[3],b[3],fma(u[2],b[2],u[1]*b[1])));
    radial := (q[1]*q[1]-u*u)*cat(1,a,b);
    spin := 2*q[1];
    around := spin*crossPair(u,a,b);
    segment := cat(1,p,p)+(2*along+radial+around);
  end worldSegment;

  function clearance "Squared intrusion into the surface safety margin, Ericson (2005), section 5.1.9"
    input Real arm[6], trunk[6], separation;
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
    gap := sqrt(delta*delta+1e-10)-separation;
    loss := min(2.0,max(0.0,(0.04-gap)*(1/0.04)))^2;
  end clearance;

  function armScores "Elbows, wrists and hands against pelvis, hips and thighs"
    input Real xp[93], xq[124];
    output Real loss;
  protected
    constant Integer arm[6]={27,28,29,31,32,33}, trunk[5]={1,2,13,3,14};
    // The reference sums link radii in the source precision before deploying the policy.
    constant Real distance[5]={0.105,0.095,0.095,0.090,0.090};
    // Reduce contributions by limb in the transpose of the pose broadcast.
    // Trunk columns are pelvis, left/right hip and left/right thigh.
    // Each arm contributes three shapes, left first and right second.
    constant Integer leg[5]={1,2,3,2,3}, side[6]={1,1,1,2,2,2};
    Real armFrame[6,3,7], trunkFrame[5,2,7], link[6], part[6];
  algorithm
    for k in 1:3 loop
      for i in 1:6 loop
        armFrame[i,k,:] := geometryFrame(xp,xq,arm[i]);
      end for;
    end for;
    for k in 1:2 loop
      for j in 1:5 loop
        trunkFrame[j,k,:] := geometryFrame(xp,xq,trunk[j]);
      end for;
    end for;
    loss := 0;
    for i in 1:6 loop
      for j in 1:5 loop
        link := worldSegment(armFrame[i,leg[j],:],arm[i]);
        part := worldSegment(trunkFrame[j,side[i],:],trunk[j]);
        loss := loss + clearance(link,part,distance[j]);
      end for;
    end for;
  end armScores;

  function scores "The local Jacobian holds the gait schedule and arm targets fixed"
    input Real x[627] "q, v, body xyz, quaternion, spatial velocity, COM, stride velocity, previous and current actions";
    input Real p[72] "Friction, encoders, COM offset, motor gains, action delay and clock inputs";
    input Real gait[18], reference[6];
    output Real y[26] "Weighted rewards, penalty, return and termination";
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
    terms[9:15] := footScores(x[93:95],x[111:113],x[193:196],x[217:220],x[331:336],x[367:372],x[478:480],gait,heading,reference[3:6]);
    terms[17:20] := gait[18]*swingScores(q,x[72:164],x[289:474],x[478:480],heading,reference[1:2],gait[9]);
    terms[16] := armScores(x[72:164],x[165:288]);
    warning := hazard(q[1:7],v);
    total := 0;
    for i in 1:23 loop
      y[i] := integratedWeights[i]*terms[i];
      total := total+y[i];
    end for;
    y[24:26] := {warning[1],total+warning[1],warning[2]};
  end scores;

  function evaluate "Local values and command for the isolated task checks"
    input Real x[627], p[72], gait[18], reference[6];
    output Real y[225];
  protected
    Real q[36], v[35], action[29], previous[29], avg[2];
  algorithm
    q := x[1:36];
    v := x[37:71];
    previous := x[570:598];
    action := x[599:627];
    avg := x[568:569];
    y[1:26] := scores(x,p,gait,reference);
    y[27:196] := criticFrame(q,v,action,p,gait[1:8],avg);
    y[197:225] := command(q[8:36],previous,action,p[34:62],p[63]);
  end evaluate;

  function finish "Update the sensors, apply a rigid push and read the previous stride"
    input Real x[627] "Motion, selected pelvis history sample and two actions";
    input Real p[72], gait[18], reference[6];
    input Real events[97] "93 sensor noise values, world push x/y/yaw, age of history sample";
    output Real y[360] "Scores, value observations, next actor frame and physical state";
  protected
    Real z[627], sampleBeforePush[93], q[4], dv[3], dw[3], shift[6], delta[2];
    Real angle, c, s, task[26], critic[170];
  algorithm
    sampleBeforePush := proprioception(x[1:36],x[37:71],x[599:627],p[2:30]);
    q := x[4:7];
    dv := {events[94], events[95], 0.0};
    dw := {0.0, 0.0, events[96]};
    z := x;
    z[37:39] := x[37:39] + dv;
    z[40:42] := x[40:42] + rotate({q[1],-q[2],-q[3],-q[4]},dw);
    shift := cat(1,dw,dv+cross(dw,x[478:480]-x[1:3]));
    // The first spatial velocity belongs to the inertial world.
    for i in 1:30 loop
      z[289+6*i:294+6*i] := x[289+6*i:294+6*i] + shift;
    end for;
    angle := atan2(2*(q[1]*q[4]+q[2]*q[3]),1-2*(q[3]^2+q[4]^2));
    c := cos(angle);
    s := sin(angle);
    delta := (x[1:2] - x[568:569]) / (max(1.0,events[97])*0.02);
    z[568:569] := {c*delta[1]+s*delta[2],-s*delta[1]+c*delta[2]};
    task := scores(z,p,gait,reference);
    critic := criticFrame(z[1:36],z[37:71],z[599:627],p,gait[1:8],z[568:569]);
    y := cat(1,task,critic,sampleBeforePush+events[1:93],z[1:71]);
  end finish;

  function accumulate "Pull the held motor target back into the initial state and action pair"
    input Real state[71], position[29], previous[29], action[29], direct[60];
    output Real result[131];
  algorithm
    result := cat(1,state[1:7],state[8:36]+position,state[37:71],
      previous+direct[3:31],action+direct[32:60],direct[1:2]);
  end accumulate;

  function timeline "Update the command, both timers and the stride history address"
    input Real c[9] "Clock at the start of the action";
    input Real counters[4] "Command and push timers, available stride samples and episode age";
    input Real draws[11] "Candidate push, command, cadence multipliers and two timer samples";
    output Real info[18] "Next clock and counters, actual push, selected lag and initial mirror weight";
  protected
    Real commandData[9], before[18], motion[5], rawPhase, age, lag, samples, low;
    Boolean updateCommand, changed, push;
  algorithm
    before := clockFeatures(c);
    updateCommand := counters[1] <= 1;
    push := counters[2] <= 1;
    commandData := c;
    if updateCommand then
      commandData[1:6] := draws[4:9];
    end if;
    changed := abs(commandData[1]-c[1]) > 1e-6 or abs(commandData[2]-c[2]) > 1e-6 or abs(commandData[3]-c[3]) > 1e-6;
    motion := gaitMotion(commandData);
    // Two steps per stride. Advance with cadence directly to avoid rounding
    // the reciprocal twice and accumulating a bias in the policy phase.
    rawPhase := c[7]+(0.02*motion[4])*0.5;
    commandData[7] := if motion[5] < 0.5 then 0.0 else if rawPhase >= 1 then rawPhase-1 else rawPhase;
    commandData[8] := if changed then 0.0 else c[8]+1;
    age := min(counters[3]+1,95.0);
    samples := (2/motion[4])*(1/0.02);
    low := floor(samples);
    // Round to the nearest integer, with exact half strides going to the even sample.
    lag := if samples-low < 0.5 then low else if samples-low > 0.5 then low+1
      else low+(low-2*floor(low*0.5));
    info[1:9] := commandData;
    info[10:13] := {if updateCommand then draws[10] else counters[1]-1,
      if push then draws[11] else counters[2]-1,age,counters[4]+1};
    info[14:16] := if push then draws[1:3] else zeros(3);
    info[17:18] := {min(age,max(1.0,lag)),before[10]};
  end timeline;

  function stimuli "Disturbance, observation and command draws for a single transition"
    input Real u[83] "Independent samples on [0,1)";
    output Real events[104];
  protected
    Real angle, magnitude, command[3], tiny, direction;
    constant Real lo[3] = {-0.8,-0.5,-1.2};
    constant Real hi[3] = {1.2,0.5,1.2};
    constant Real fine[3] = {0.3,0.2,0.4};
    constant Real lowGain[3] = {0.75,0.6,0.3};
    constant Real highGain[3] = {1.3,1.6,2};
  algorithm
    for i in 1:64 loop
      events[i] := (2*u[i]-1)*(if i <= 29 then 0.01 else if i <= 61 then 0.1 else 0.05);
    end for;
    events[65:93] := zeros(29);
    angle := (2*u[65]-1)*3.141592653589793;
    magnitude := sqrt(u[66]);
    events[94:96] := {magnitude*cos(angle),magnitude*sin(angle),0.6*(2*u[67]-1)};
    // The three special cases use disjoint regions of the same mixture draw.
    direction := floor(3*u[75]);
    tiny := (if direction == 2 then 0.05+0.15*u[76] else 0.03+0.07*u[76])*
      (if u[77] < 0.5 then -1 else 1);
    for i in 1:3 loop
      command[i] := if u[68] > 0.9 then (if direction == i-1 then tiny else 0)
        else if u[68] < 0.2 or u[71+i] < 0.3 then 0
        else if u[68] < 0.6 then fine[i]*(2*u[68+i]-1)
        else lo[i]+(hi[i]-lo[i])*u[68+i];
      events[96+i] := command[i];
      events[99+i] := if u[78] < 0.3 then 1 else
        exp(log(lowGain[i])+u[78+i]*(log(highGain[i])-log(lowGain[i])));
    end for;
    events[103:104] := {100+floor(200*u[82]),150+floor(250*u[83])};
  end stimuli;

  function standingStart "Randomized episode with a fresh command and noisy proprioception"
    input Real u[187];
    output Real state[304];
  protected
    Real draws[104], axis[3], angle, center, halfRange;
  algorithm
    draws := stimuli(u[105:187]);
    state := zeros(304);
    state[1:3] := {0.05*(2*u[1]-1),0.05*(2*u[2]-1),height+0.01*(2*u[3]-1)};
    axis := {0.1*(2*u[4]-1),0.1*(2*u[5]-1),0.2*(2*u[6]-1)};
    angle := sqrt(axis*axis);
    state[4] := cos(0.5*angle);
    state[5:7] := (sin(0.5*angle)/(angle+1e-9))*axis;
    state[37:42] := {0.5,0.5,0.2,0.52,0.52,0.78} .* (2*u[7:12]-ones(6));
    state[136] := 0.3+0.9*u[42];
    for i in 1:29 loop
      center := 0.5*(D.jointRange[i,1]+D.jointRange[i,2]);
      halfRange := 0.45*(D.jointRange[i,2]-D.jointRange[i,1]);
      state[7+i] := min(center+halfRange,max(center-halfRange,neutral[i]+0.1*(2*u[12+i]-1)));
      state[136+i] := 0.01*(2*u[42+i]-1);
      state[168+i] := 0.8+0.4*u[74+i];
    end for;
    state[166:168] := {0.025,0.05,0.05} .* (2*u[72:74]-ones(3));
    state[198] := if u[104] < 0.5 then 1 else 0;
    state[199:204] := draws[97:102];
    state[208:209] := draws[103:104];
    state[212:304] := proprioception(state[1:36],state[37:71],zeros(29),state[137:165])+draws[1:93];
  end standingStart;

  function learnerSchedule "Joystick demo warmup, moving average and curriculum at the next update"
    input Real completed;
    output Real schedule[30];
  algorithm
    for i in 1:8 loop
      schedule[i] := 0.0006*min(1.0,(8*completed+i-1)/800);
    end for;
    for i in 1:20 loop
      schedule[8+i] := 0.0002*min(1.0,(20*completed+i-1)/2000);
    end for;
    schedule[29] := min(0.999,(1+completed)/(10+completed));
    schedule[30] := min(1.0,max(0.0,(completed-2000)/4000));
  end learnerSchedule;

  function resetObservation "Both initialization and independent reset have zero stride history"
    input Real state[304];
    output Real sensors[170];
  protected
    Real features[18];
  algorithm
    features := clockFeatures(state[199:207]);
    sensors := criticFrame(state[1:36],state[37:71],state[107:135],state[136:207],features[1:8],zeros(2));
  end resetObservation;

  function credit "Discounted episodic loss and seeds for a mean over independent worlds"
    input Real previous[3] "Accrued reward, running discount and return of closed episodes";
    input Real endPoint[6] "Reward, termination, step value, restart value, episode age and boundary value";
    input Real batch[2] "Number of worlds and end of window indicator";
    output Real state[7] "Next accumulator, reward and value seeds, reset indicator and loss";
  protected
    Boolean term,timeout;
    Real next[3],rewardWeight,valueWeight;
  algorithm
    term := endPoint[2] > 0.5;
    timeout := endPoint[5] >= 1000;
    (next,rewardWeight,valueWeight) := Rumoca.ReinforcementLearning.DiscountedWindow.advance(
      previous,endPoint[1],if batch[2]>0.5 and not (term or timeout) then endPoint[6] else endPoint[3],
      endPoint[4],0.99,term,timeout,batch[2]>0.5,true);
    state[1:3] := next;
    state[4:7] := {-rewardWeight/batch[1],-valueWeight/batch[1],
      if term or timeout then 1.0 else 0.0,-next[3]/batch[1]};
  end credit;

  function feedback "Cut the future-state gradient at the independent reset"
    input Real weights[3] "Reward and value seeds and reset indicator";
    input Real carry[100] "Pose, velocity and previous action cotangents";
    input Real valueBar[170] "Cotangent of the privileged observation from the critic";
    input Real sensorBar[93] "Future policies' cotangent of the newest sensor frame";
    output Real bar[360] "Task and sensor seeds in finish order";
  algorithm
    bar := zeros(360);
    bar[25] := weights[1];
    bar[27:196] := valueBar;
    if weights[3] < 0.5 then
      // The last 29 actor channels hold a noiseless copy of the applied policy action.
      bar[197:260] := sensorBar[1:64];
      bar[261:289] := sensorBar[65:93]+carry[72:100];
      bar[290:360] := carry[1:71];
    end if;
  end feedback;

  function historySource "Physical snapshot for a lag of a sampled collector state"
    input Real query[5] "FIFO length, history length, physical slot, lag and episode age";
    output Real source "Zero-based snapshot index or -1 on an invalid lookup";
  protected
    Integer nextSlot, readSlot, elapsed;
  algorithm
    (nextSlot,readSlot,elapsed) := Rumoca.ReinforcementLearning.ReplayHistory.address(
      integer(query[1]),integer(query[2]),integer(query[3]),integer(query[4]),integer(query[5]),true);
    source := readSlot;
  end historySource;

  function strideAdjoint "Return the position seed and route the delayed stride cotangent"
    input Real gradient[131];
    input Real pending[2], delayed[2], lag;
    output Real result[4] "Current and earlier pelvis cotangents";
  algorithm
    result[1:2] := gradient[1:2]+pending;
    result[3:4] := delayed;
    if lag <= 1 then
      result[1:2] := result[1:2]+gradient[130:131];
    else
      result[3:4] := delayed+gradient[130:131];
    end if;
  end strideAdjoint;

  input Real episodeUniform[187]=fill(0.5,187), stepUniform[83]=fill(0.5,83), completed=0;
  output Real freshEpisode[304], disturbance[104], rates[30];
  input Real features[627]=zeros(627), context[72]=zeros(72);
  input Real events[97]=zeros(97), plantSeed[71]=zeros(71), taskSeed[60]=zeros(60);
  input Real positionSeed[29]=zeros(29), previousSeed[29]=zeros(29), actionSeed[29]=zeros(29);
  input Real timers[4]=zeros(4), randomEvents[11]=zeros(11), accrued[3]={0,1,0};
  input Real outcome[6]=zeros(6), batch[2]={1,0}, carry[100]=zeros(100);
  input Real restartState[304]=zeros(304), valueSeed[170]=zeros(170), sensorSeed[93]=zeros(93);
  output Real resetFrame[170];
  input Real historyQuery[5]={1,1,0,0,0};
  output Real historySlot;
  input Real pending[2]=zeros(2), delayed[2]=zeros(2), lag=1;
  output Real timeInfo[18], checkpoint[7], feedbackSeed[360], strideSeed[4];
  output Real control[29], frame[360], adjoint[131];
  output Real targets[6], clockState[18], values[225];
protected
  Clock tick = Clock(1,50);
equation
  when tick then
    freshEpisode = standingStart(sample(episodeUniform));
    disturbance = stimuli(sample(stepUniform));
    rates = learnerSchedule(sample(completed));
    historySlot = historySource(sample(historyQuery));
    timeInfo = timeline(sample(context[64:72]),sample(timers),sample(randomEvents));
    resetFrame = resetObservation(sample(restartState));
    checkpoint = credit(sample(accrued),sample(outcome),sample(batch));
    feedbackSeed = feedback(checkpoint[4:6],sample(carry),sample(valueSeed),sample(sensorSeed));
    strideSeed = strideAdjoint(adjoint,sample(pending),sample(delayed),sample(lag));
    clockState = clockFeatures(sample(context[64:72]));
    targets = localFrame(sample(features));
    control = command(sample(features[8:36]),sample(features[570:598]),sample(features[599:627]),
      sample(context[34:62]),sample(context[63]));
    frame = finish(sample(features),sample(context),clockState,targets,sample(events));
    adjoint = accumulate(sample(plantSeed),sample(positionSeed),sample(previousSeed),
      sample(actionSeed),sample(taskSeed));
    values = evaluate(sample(features),sample(context),clockState,targets);
  end when;
end G1Joystick;
