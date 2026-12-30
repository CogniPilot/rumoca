// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 The NablaPO Authors
// Copyright 2026 CogniPilot Foundation.
// Adapted to Modelica from sailab-ai/NablaPO 7519cca, tasks/hoi/{geometry,env,blocks}.py.
model G1CarryTask "Contact labels, reset probes, rewards and observations for the nominal G1 carry clip"
  import O = Rumoca.MultiBodyLie.HingeObservations;
  import rotation = Rumoca.LieGroups.SO3.Quat.to_DCM;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import Box = Rumoca.MultiBodyLie.BoxManifold;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import Rig = HingeRig;
  import Load = G1CarryData;

  constant Integer tracked[14]={1,3,5,7,9,11,13,16,18,20,23,25,27,30};
  constant Integer contactShape[11]={29,33,28,32,27,31,26,30,24,25,1}
    "Left and right hands, wrists, elbows and shoulders, torso, head and pelvis";

  function bodies "Origin, unit orientation, angular and linear velocity of each robot body"
    input Real x[84];
    output Real links[30,13];
  protected
    Real joint[15];
  algorithm
    links := zeros(30,13);
    links[1,:] := O.root(x[1:7],x[44:49]);
    for i in 1:29 loop
      joint := G1Tree.hingeData(i,x[i+7]);
      links[i+1,:] := O.child(links[Rig.parent[i+1],:],joint[1:14],x[49+i]);
    end for;
  end bodies;

  function contactLoad "Normal force by monitored shape, any robot contact and any floor contact"
    input Real rows[64,5];
    output Real loads[13];
  protected
    Real f;
  algorithm
    loads := zeros(13);
    for i in 1:64 loop
      if rows[i,1] < 0 then
        loads[13] := 1;
      elseif rows[i,1] > 0 then
        loads[12] := 1;
        f := rows[i,2]+rows[i,3]+rows[i,4]+rows[i,5];
        for j in 1:11 loop
          if rows[i,1] == contactShape[j] then
            loads[j] := loads[j]+f;
          end if;
        end for;
      end if;
    end for;
  end contactLoad;

  function residualScale "Convert policy units to joint radians"
    input Real factor;
    output Real scales[29];
  algorithm
    for i in 1:29 loop
      scales[i] := factor*Rig.effortLimit[i]/Load.kp[i];
    end for;
  end residualScale;

  function command "Residual policy around the next reference pose, in actuator order"
    input Real action[29], nextJoint[29];
    output Real motor[58] "Target followed by the actual normalized action";
  protected
    Real scale, scales[29];
  algorithm
    scales := residualScale(0.25);
    for i in 1:29 loop
      scale := scales[i];
      motor[i] := min(Load.controlRange[i,2],max(Load.controlRange[i,1],nextJoint[i]+scale*action[i]));
      motor[29+i] := (motor[i]-nextJoint[i])/scale;
    end for;
  end command;

  function pointGap "Signed distance in the local frame of a box"
    input Real x[3], half[3];
    output Real d;
  protected
    Real q[3], outside[3], nearest;
  algorithm
    for i in 1:3 loop
      q[i] := abs(x[i])-half[i];
      outside[i] := max(q[i],0.0);
    end for;
    nearest := max(q[1],max(q[2],q[3]));
    d := if nearest > 0 then sqrt(outside*outside+1e-20) else nearest;
  end pointGap;

  function axisSlope "Sign of the directional derivative of the box SDF along ab"
    input Real x[3], ab[3], half[3];
    output Real slope;
  protected
    Real outside[3], margin[3], direction[3], nearest;
  algorithm
    for i in 1:3 loop
      outside[i] := x[i]-min(half[i],max(-half[i],x[i]));
      margin[i] := abs(x[i])-half[i];
      direction[i] := if x[i] > 0 then ab[i] elseif x[i] < 0 then -ab[i] else abs(ab[i]);
    end for;
    nearest := max(margin[1],max(margin[2],margin[3]));
    // At an edge the right derivative is the largest active face slope.
    slope := if margin[1] == nearest then direction[1] elseif margin[2] == nearest then
      direction[2] else direction[3];
    if margin[2] == nearest then
      slope := max(slope,direction[2]);
    end if;
    if margin[3] == nearest then
      slope := max(slope,direction[3]);
    end if;
    if nearest > 0 then
      slope := outside*ab;
    end if;
  end axisSlope;

  function nearestAxis "Minimize the convex segment gap, freezing the coordinate for the VJP"
    input Real capsule[9], box[10];
    output Real t;
  protected
    Real a[3], b[3], ab[3], h[3], halfAxis[3], lo, hi;
  algorithm
    halfAxis := capsule[7]*capsule[4:6];
    a := R.inverseRotate(box[4:7],capsule[1:3]-halfAxis-box[1:3]);
    b := R.inverseRotate(box[4:7],capsule[1:3]+halfAxis-box[1:3]);
    ab := b-a;
    h := box[8:10];
    lo := 0;
    hi := 1;
    for j in 1:40 loop
      t := 0.5*(lo+hi);
      if axisSlope(a+t*ab,ab,h) < 0 then
        lo := t;
      else
        hi := t;
      end if;
    end for;
    t := if lo == 0 then 0.0 elseif hi == 1 then 1.0 else 0.5*(lo+hi);
  end nearestAxis;

  function capsuleGap "Signed separation at the selected segment coordinate"
    input Real capsule[9], box[10], t;
    output Real d;
  protected
    Real a[3], b[3], halfAxis[3];
  algorithm
    halfAxis := capsule[7]*capsule[4:6];
    a := R.inverseRotate(box[4:7],capsule[1:3]-halfAxis-box[1:3]);
    b := R.inverseRotate(box[4:7],capsule[1:3]+halfAxis-box[1:3]);
    d := pointGap(a+t*(b-a),box[8:10])-capsule[8];
  end capsuleGap;

  function distances "Reuse the same closest-point calculation during reset and replay"
    input Real q[43];
    output Real gaps[11];
  protected
    Real links[30,13];
  algorithm
    links := bodies(cat(1,q,zeros(41)));
    gaps := observedGaps(q[37:43],links,locate(q[37:43],links));
  end distances;

  function prepare "The host excludes the last two frames of each clip from starts"
    input Real q[43], nextJoint[29];
    output Real row[52] "Gaps, binary labels, admission (0 reject, 1 clear, 2 probe), probe target";
  protected
    Real nearest, d[11];
  algorithm
    d := distances(q);
    nearest := d[1];
    for i in 1:11 loop
      row[i] := d[i];
      row[11+i] := if d[i] < 0.03 then 1.0 else 0.0;
      nearest := min(nearest,d[i]);
    end for;
    row[23] := if nearest >= 0.005 then 1.0 elseif nearest >= -0.03 then 2.0 else 0.0;
    for i in 1:29 loop
      row[23+i] := min(Load.controlRange[i,2],max(Load.controlRange[i,1],nextJoint[i]));
    end for;
  end prepare;

  function admissible "Check robot velocity change and the last substep's robot-box contacts"
    input Real original[35], finalVelocity[35], gaps[66];
    output Real probe[3] "Worst penetration, speed change and acceptance flag";
  protected
    Real pen, delta;
  algorithm
    pen := 0;
    delta := 0;
    for i in 1:66 loop
      pen := max(pen,-gaps[i]);
    end for;
    for i in 1:35 loop
      delta := max(delta,abs(finalVelocity[i]-original[i]));
    end for;
    probe := {pen,delta,if pen <= 0.03 and delta <= 2.0 then 1.0 else 0.0};
  end admissible;

  function bodyGradient "Reverse topological traversal of the articulated observation tree"
    import rotationTorque = Rumoca.MultiBodyLie.HingeLoads.rotationTorque;
    import K = Rumoca.MultiBodyLie.FusedKinematics;
    input Real x[84], links[30,13], seed[30,13], direct[84];
    output Real gradient[84];
  protected
    Real bar[30,12], axis[3], raised[14], base[13];
    Integer i, p;
  algorithm
    gradient := direct;
    for j in 1:30 loop
      bar[j,:] := cat(1,seed[j,1:3],rotationTorque(links[j,4:7],seed[j,4:7]),seed[j,8:13]);
    end for;
    for j in 1:29 loop
      i := 31-j;
      p := Rig.parent[i];
      axis := K.rotate(links[i,4:7],Rig.axis[i-1,:]);
      raised := O.hingeLoad(bar[i,:],links[i,1:3]-links[p,1:3],axis,x[48+i],links[p,8:10]);
      bar[p,:] := bar[p,:]+raised[1:12];
      gradient[6+i] := gradient[6+i]+raised[13];
      gradient[48+i] := gradient[48+i]+raised[14];
    end for;
    base := O.rootLoad(bar[1,:],links[1,4:7],x[4:7],links[1,8:10],zeros(4),zeros(4));
    gradient[1:7] := gradient[1:7]+base[1:7];
    gradient[44:49] := gradient[44:49]+base[8:13];
  end bodyGradient;

  function cost "Nominal tracking rewards, hazard penalty, total and termination"
    input Real x[84], links[30,13], previous[29], applied[29];
    input Real ref[84], targetLinks[30,13], contact[33]
      "Current contacts, reference labels, and channels present anywhere in the clip";
    output Real terms[14];
  protected
    Real anchor[3,3], desired[3,3], yaw, c, s, turn[3,3], center[3];
    Real root[3,3], targetRoot[3,3], pos, ori, lin, ang, limit, lower, upper, z, tilt, boxError;
    Real actualBox[3,3], targetBox[3,3], errorR[3,3], sine[3], angle;
    Real weights[11];
    Integer j;
  algorithm
    anchor := rotation(links[16,4:7]);
    desired := rotation(targetLinks[16,4:7]);
    yaw := atan2(anchor[2,:]*desired[1,:],anchor[1,:]*desired[1,:]);
    c := cos(yaw);
    s := sin(yaw);
    turn := [c,-s,0;s,c,0;0,0,1];
    center := {links[16,1],links[16,2],targetLinks[16,3]};
    pos := 0;
    ori := 0;
    lin := 0;
    ang := 0;
    for i in 1:14 loop
      j := tracked[i];
      pos := pos+sum((center+turn*(targetLinks[j,1:3]-targetLinks[16,1:3])-links[j,1:3]).^2.0);
      ori := ori+sum((turn*rotation(targetLinks[j,4:7])-rotation(links[j,4:7])).^2.0);
      lin := lin+sum((links[j,11:13]-targetLinks[j,11:13]).^2.0);
      ang := ang+sum((links[j,8:10]-targetLinks[j,8:10]).^2.0);
    end for;
    limit := 0;
    for i in 1:29 loop
      lower := 0.95*Rig.jointRange[i,1]+0.05*Rig.jointRange[i,2];
      upper := 0.05*Rig.jointRange[i,1]+0.95*Rig.jointRange[i,2];
      limit := limit+max(x[i+7]-upper,0.0)+max(lower-x[i+7],0.0);
    end for;
    actualBox := rotation(x[40:43]/sqrt(x[40:43]*x[40:43]));
    targetBox := rotation(ref[40:43]/sqrt(ref[40:43]*ref[40:43]));
    errorR := transpose(targetBox)*actualBox;
    sine := 0.5*{errorR[3,2]-errorR[2,3],errorR[1,3]-errorR[3,1],errorR[2,1]-errorR[1,2]};
    angle := atan2(sqrt(sine*sine+1e-8),0.5*(errorR[1,1]+errorR[2,2]+errorR[3,3]-1));
    boxError := sum((x[37:39]-ref[37:39]).^2.0);
    z := abs(x[3]-ref[3]);
    root := rotation(links[1,4:7]);
    targetRoot := rotation(targetLinks[1,4:7]);
    tilt := abs(root[3,3]-targetRoot[3,3]);
    terms[1] := 0.01*exp(-sum((links[16,1:3]-targetLinks[16,1:3]).^2.0)/0.09);
    terms[2] := 0.01*exp(-0.5*sum((anchor-desired).^2.0)/0.16);
    terms[3] := 0.02*exp(-pos/14/0.09);
    terms[4] := 0.02*exp(-0.5*ori/14/0.16);
    terms[5] := 0.02*exp(-lin/14);
    terms[6] := 0.02*exp(-ang/14/3.14^2);
    terms[7] := -0.002*sum((applied-previous).^2.0);
    terms[8] := -0.04*limit;
    // Hands and wrists are required even when absent from the reference motion.
    weights := cat(1,ones(4),contact[27:33]);
    terms[9] := 0.01*(1-sum(weights.*(contact[1:11]-contact[12:22]).^2.0)/sum(weights));
    terms[10] := 0.02*exp(-boxError/0.15^2);
    terms[11] := 0.005*(exp(-0.5*sum((actualBox-targetBox).^2.0)/0.16)+1-angle/3.141592653589793);
    terms[12] := -0.04*((max(z-0.08,0.0)/0.17)^2+(max(tilt-0.1,0.0)/0.7)^2);
    terms[13] := sum(terms[1:12]);
    terms[14] := if z>0.25 or tilt>0.8 or boxError>0.25 or
      actualBox[3,:]*targetBox[3,:]<cos(0.7853981633974483) then 1.0 else 0.0;
  end cost;

  function payloadFrame
    input Real q[7];
    output Real box[10];
  algorithm
    box := Box.pose(cat(1,q[1:3],q[4:7]/sqrt(q[4:7]*q[4:7])),
      cat(1,Load.center,Load.orientation,Load.half));
  end payloadFrame;

  function featureShape
    input Real links[30,13];
    input Integer j;
    output Real capsule[9];
  algorithm
    capsule := H.geomPose(links[Rig.body[j],1:7],cat(1,Rig.geomCenter[j,:],
      Load.geomOrientation[j,:],{Load.geomHalfLength[j],Rig.radius[j]}));
  end featureShape;

  function locate "Select closest features in the forward pass"
    input Real q[7], links[30,13];
    output Real markers[11];
  protected
    Real box[10];
  algorithm
    box := payloadFrame(q);
    for i in 1:11 loop
      markers[i] := nearestAxis(featureShape(links,contactShape[i]),box);
    end for;
  end locate;

  function observedGaps "Differentiate the separation at the selected closest point"
    input Real q[7], links[30,13], markers[11];
    output Real gaps[11];
  protected
    Real box[10], capsule[9];
  algorithm
    box := payloadFrame(q);
    for i in 1:11 loop
      capsule := featureShape(links,contactShape[i]);
      gaps[i] := capsuleGap(capsule,box,markers[i]);
    end for;
  end observedGaps;

  function orientation
    input Real q[4];
    output Real A[3,3];
  algorithm
    A := rotation(q/sqrt(q*q));
  end orientation;

  function headingVelocity
    input Real root[3,3], velocity[3];
    output Real heading[3];
  protected
    Real yaw, c, s;
  algorithm
    yaw := atan2(root[2,1],root[1,1]);
    c := cos(yaw);
    s := sin(yaw);
    heading := {c*velocity[1]+s*velocity[2],-s*velocity[1]+c*velocity[2],velocity[3]};
  end headingVelocity;

  function goalFrame "One clip-only block per reference pose"
    input Real ref[84];
    output Real goal[68];
  protected
    Real root[3,3];
  algorithm
    root := orientation(ref[4:7]);
    goal := cat(1,ref[8:36]-Load.neutral,0.2*ref[50:78],-root[3,:],
      0.5*ref[47:49],headingVelocity(root,ref[44:46]),{ref[3]});
  end goalFrame;

  function observations "State-dependent parts of the actor, goal and privileged critic features"
    input Real x[84], links[30,13], applied[29];
    input Real goals[5,7] "Object poses at reference offsets 0, 2, 4, 8 and 16";
    input Real frameData[7] "Reference torso quaternion, pelvis height, clip phase and prior miss count";
    input Real gaps[11], feedback[24] "Contact labels, 11 loads and 2 touch flags";
    output Real obs[183];
  protected
    Real root[3,3], A[3,3], center[3], box[3,3], aim[3,3], relative[3,3], miss;
    Boolean required, have;
  algorithm
    root := rotation(links[1,4:7]);
    A := transpose(rotation(links[16,4:7]));
    center := links[16,1:3];
    box := orientation(x[40:43]);
    aim := A*rotation(frameData[1:4]);
    obs[1:93] := cat(1,x[8:36]-Load.neutral,0.2*x[50:78],0.5*x[47:49],-root[3,:],applied);
    obs[94:99] := cat(1,aim[:,1],aim[:,2]);
    for i in 1:5 loop
      relative := A*orientation(goals[i,4:7]);
      obs[91+9*i:99+9*i] := cat(1,A*(goals[i,1:3]-center),relative[:,1],relative[:,2]);
    end for;
    relative := A*box;
    obs[145:159] := cat(1,A*(x[37:39]-center),relative[:,1],relative[:,2],
      A*x[79:81],relative*x[82:84]);
    for i in 1:11 loop
      obs[159+i] := max(-0.05,min(gaps[i],0.3));
    end for;
    obs[171] := sum(feedback[12:17])/100;
    required := max(feedback[1:4]) > 0.5;
    have := min(gaps[1:4]) < 0.03;
    miss := if required and not have then frameData[7]+1.0 else 0.0;
    obs[172:183] := cat(1,feedback[23:24],{x[3]-frameData[5]},headingVelocity(root,x[44:46]),
      x[37:39]-goals[1,1:3],{0.5*sum((box-orientation(goals[1,4:7])).^2.0),miss,frameData[6]/657});
  end observations;

  function featureGradient "Accumulate direct and closest-point paths before one tree sweep"
    input Real x[84], links[30,13], direct[84], seed[30,13], box[7], geometry[30,13];
    output Real gradient[84];
  protected
    Real state[84];
  algorithm
    state := direct;
    state[37:43] := direct[37:43]+box;
    gradient := bodyGradient(x,links,seed+geometry,state);
  end featureGradient;

  input Real factor=0.25;
  output Real scales[29];
  input Real raw[84]=zeros(84), action[29]=zeros(29), contactRows[64,5]=zeros(64,5);
  output Real motion[30,13], ctrl[58], forces[13];
  input Real initialRate[35]=zeros(35), settledRate[35]=zeros(35), separation[66]=zeros(66);
  output Real settled[3];
  input Real reference[43]=zeros(43), target[29]=zeros(29);
  output Real features[52];
  input Real seed[30,13]=zeros(30,13), direct[84]=zeros(84);
  output Real gradient[84];
  input Real frame[84]=zeros(84), expected[30,13]=zeros(30,13), contact[33]=zeros(33);
  input Real previous[29]=zeros(29), applied[29]=zeros(29);
  output Real terms[14];
  input Real payload[7]=zeros(7);
  output Real markers[11];
  output Real distancesToPayload[11];
  output Real goal[68];
  input Real goals[5,7]=zeros(5,7), frameData[7]=zeros(7), feedback[24]=zeros(24);
  output Real obs[183];
  input Real boxSeed[7]=zeros(7), geometrySeed[30,13]=zeros(30,13);
  output Real featureBar[84];
equation
  scales = residualScale(factor);
  featureBar = featureGradient(raw,motion,direct,seed,boxSeed,geometrySeed);
  obs = observations(raw,motion,applied,goals,frameData,distancesToPayload,feedback);
  goal = goalFrame(frame);
  distancesToPayload = observedGaps(payload,motion,markers);
  markers = locate(payload,motion);
  terms = cost(raw,motion,previous,applied,frame,expected,contact);
  gradient = bodyGradient(raw,motion,seed,direct);
  motion = bodies(raw);
  ctrl = command(action,target);
  forces = contactLoad(contactRows);
  features = prepare(reference,target);
  settled = admissible(initialRate,settledRate,separation);
end G1CarryTask;
