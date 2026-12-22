// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Outdoor.Ocean;
model MicroDuckRollerSystem "Island MicroDuck on passive inline skates, with the page policy interface; neural inference remains external"
  import M = RumPakStd.Entities.Humanoid.Microduck;
  input Real gripActive=0, gripTarget[3]=zeros(3), gripVelocity[3]=zeros(3);
  input Real waterHeight=-1000 "Free surface in plant coordinates";
  input Real windENU[3]=zeros(3) "Local air velocity in plant axes [m/s]";
  Real airEffort[6]=M.airLoad(windENU,plant.trunk.v_0,plant.bodyRotation[1,:,:],
    plant.trunk.frame_a.R.w,immersedFraction);
  input Real waterVelocity[3]=zeros(3) "Local current in the plant frame";
  output Real gripForce[3] "Rope force on the beak in world axes";
  Real gripTorque[3], waterForce[3], waterTorque[3];
  Real beakOffset[3],beakPosition[3],beakVelocity[3],springForce[3];
  output Real gripUtilization "Demand divided by estimated two-pad grip capacity";
  Real loadMagnitude,seating,gripCapacity;
  Real immersedFraction,waterRelative[3],wetOmega[3];
  parameter Real upperLegLength=0.042190056700720374;
  parameter Real lowerLegLength=0.04939635614091388;
  parameter Real hipWidth=0.035;
  parameter Real footLength=0.07;
  parameter Real footWidth=0.04;
  parameter Real jawMass=0.005;
  parameter Real jawLength=0.03;
  parameter Real cameraPeriod=0.10;
  parameter Integer cameraRows=24;
  parameter Integer cameraColumns=32;
  parameter Real torqueConstant=0.8;
  parameter Real windingResistance=2;
  parameter Real thermalCapacity=5;
  parameter Real cooling=0.2;
  parameter Real batteryEnergy=20000;
  parameter Real goal[3]={0.60,0,0.12};
  // Original manual and rendered-sensor inputs retain their names and types.
  input Real action[15]={0,0,0,0,0,0,0,0,0,-1,0,0,0,0,0};
  input Boolean usePolicyPosition=false;
  input Real policyPosition[15]=zeros(15) "Native proposed radians; each servo enforces its physical limits";
  input Real cameraRGB[cameraRows,cameraColumns,3]=zeros(cameraRows,cameraColumns,3) "Rendered RGB supplied by Three.js";
  input Real cameraTimestamp=0;
  input Real lidarRange[8,8]=fill(4,8,8) "Rendered ToF slant ranges from Three.js";
  input Boolean lidarValid[8,8]=fill(false,8,8);
  input Real lidarTimestamp=0;
  input Boolean usePolicyController=false "Select controller position commands; also enable usePolicyPosition for policy walking";
  // The page worker owns these held histories. They remain explicit inputs.
  input Real forwardVelocity=0 "m/s, robot forward";
  input Real lateralVelocity=0 "m/s, robot left";
  input Real steeringRate=0 "rad/s, positive turns left";
  input Real policyAction[14]=zeros(14) "Raw network offsets, radians";
  input Real previousPolicyAction[14]=zeros(14);
  input Real previousCommand[3]=zeros(3) "Held Modelica output from the previous policy tick";
  input Real previousPositionCommand[15]=zeros(15);
  input Boolean hasPreviousPositionCommand=false;
  parameter Real commandAlpha=0.2 "Native robotd Walk command EMA";
  parameter Real actionScale=0.9 "Native robotd Walk radians per raw action";
  parameter Real headLowpass=0.5;
  parameter Real legsLowpass=0.7;
  output Real imageCentroid[2];
  output Boolean imageTargetVisible;
  output Real nearestObstacle;
  output Real jointPosition[15];
  output Real jointVelocity[15];
  output Real policyJointHome[14] "Servo homes in pretrained policy order";
  output Real policyJointHalfRange[14] "Servo half-ranges in pretrained policy order";
  output Real commandedPosition[15];
  output Real motorTorque[15];
  output Real estimatedCurrent[15];
  output Real estimatedTemperature[15];
  output Real stateOfCharge;
  output Real terminalVoltage;
  output Real batteryCurrent;
  output Real trunkGyro[3];
  output Real trunkAcceleration[3];
  output Real headGyro[3];
  output Real headAcceleration[3];
  output Real bodyPosition[15,3] "Viewer only, not policy input";
  output Real bodyRotation[15,3,3] "Viewer only, not policy input";
  output Real cameraOrigin[3];
  output Real cameraToWorld[3,3];
  output Real lidarOrigin[3];
  output Real lidarToWorld[3,3];
  output Real score "Privileged reward only";
  output Boolean fallen;
  output Real policyObservation[61];
  output Real filteredCommand[3];
  output Real positionCommand[15] "Native proposed joint positions, before physical joint limits";
  output Real poseFallen(min=0, max=1) "Fall status included in the numeric pose observation";
  output Real normalizedPolicyAction[15];
  output Real clippedPolicyActions;

  input Real groundHeight[17](each unit="m")=zeros(17) "Support elevation below each contact frame";
  output Real groundProbe[17,3](each unit="m") "Contact frame origins for terrain queries";

  parameter Real selfContactStiffness(unit="N/m")=2600;
  output Real groundShapes[15,4] "World ground-contact sphere centres and radii";
  output Real selfShapes[13,7] "World self-contact capsule endpoints and radii";
  output Real selfContactStatus[3] "Contact count, maximum compression and load";
  input Real obstacleBoxes[M.ObstacleContact.slots,7]=zeros(M.ObstacleContact.slots,7);
  input Real obstacleCapsules[M.ObstacleContact.slots,7]=zeros(M.ObstacleContact.slots,7);
  output Real obstacleContactStatus[3] "Contact count, maximum compression and load from static island solids";
  final parameter Integer selfPairs[52,2]={{2,7},{2,8},{2,9},{3,7},{3,8},{3,9},{4,7},{4,8},{4,9},{1,3},{1,4},{1,6},{1,8},{1,9},{5,2},{5,3},{5,4},{5,7},{5,8},{5,9},{6,2},{6,3},{6,4},{6,7},{6,8},{6,9},{2,4},{7,9},{10,12},{10,13},{11,12},{11,13},{10,7},{10,8},{10,9},{10,1},{10,6},{11,7},{11,8},{11,9},{11,1},{11,6},{12,2},{12,3},{12,4},{12,1},{12,6},{13,2},{13,3},{13,4},{13,1},{13,6}};
  Real selfWrenches[13,6],selfOrigins[13,3],selfVelocities[13,3],selfAngularVelocities[13,3];
  Real internalWrenches[13,6],obstacleWrenches[13,6];
  input Real wheelGroundHeight[4](each unit="m")=zeros(4) "Tangent plane z intercept in the plant frame";
  input Real wheelGroundSlope[4,2]=zeros(4,2);
  output Real wheelProbe[4,3](each unit="m");
  output Real wheelPose[4,12];
  output Real wheelRate[4](each unit="rad/s");
  output Real wheelLoad[4](each unit="N");
  output Real wheelDimensions[4,2] "Radius and half-width of each tire's ground contact geometry, m";
  M.RollerSkates plant(
    wheelGroundHeight=wheelGroundHeight,
    wheelGroundSlope=wheelGroundSlope,
    wheelForce=selfWrenches[10:13,1:3],
    wheelMoment=selfWrenches[10:13,4:6],
    wheel(each bearingDamping=1.0e-4),
    upperLegLength=upperLegLength,
    lowerLegLength=lowerLegLength,
    hipWidth=hipWidth,
    footLength=footLength,
    footWidth=footWidth,
    jawMass=jawMass,
    jawLength=jawLength,
    cameraPeriod=cameraPeriod,
    cameraRows=cameraRows,
    cameraColumns=cameraColumns,
    torqueConstant=torqueConstant,
    windingResistance=windingResistance,
    thermalCapacity=thermalCapacity,
    cooling=cooling,
    batteryEnergy=batteryEnergy,
    goal=goal,
    // Exact page modelOptions physical overrides, retained in the instance.
    leftSoleContact(groundHeight=groundHeight[1], k=0, d=10.7, mu=1, v_eps=0.09),
    rightSoleContact(groundHeight=groundHeight[2], k=0, d=10.7, mu=1, v_eps=0.09),
    trunkContact(sphereCentres={{-.018,0,.015},{-.035,0,-.018}}, radiusValue=.022,
      additionalForce=selfWrenches[1,1:3]+waterForce+airEffort[1:3],
      additionalMoment=selfWrenches[1,4:6]+waterTorque+plant.bodyRotation[1,:,:]*airEffort[4:6], groundHeight=groundHeight[3], k=510, d=10.7, mu=1, v_eps=0.09),
    leftHipYawLinkContact(groundHeight=groundHeight[4], k=510, d=10.7, mu=1, v_eps=0.09),
    leftHipRollLinkContact(groundHeight=groundHeight[5], k=510, d=10.7, mu=1, v_eps=0.09),
    leftUpperLegContact(additionalForce=selfWrenches[2,1:3], additionalMoment=selfWrenches[2,4:6], groundHeight=groundHeight[6], k=510, d=10.7, mu=1, v_eps=0.09),
    leftLowerLegContact(additionalForce=selfWrenches[3,1:3], additionalMoment=selfWrenches[3,4:6], groundHeight=groundHeight[7], k=510, d=10.7, mu=1, v_eps=0.09),
    leftFootContact(additionalForce=selfWrenches[4,1:3], additionalMoment=selfWrenches[4,4:6], groundHeight=groundHeight[8], k=510, d=10.7, mu=1, v_eps=0.09),
    neckLinkContact(additionalForce=selfWrenches[5,1:3], additionalMoment=selfWrenches[5,4:6], groundHeight=groundHeight[9], k=510, d=10.7, mu=1, v_eps=0.09),
    headPitchLinkContact(groundHeight=groundHeight[10], k=510, d=10.7, mu=1, v_eps=0.09),
    headYawLinkContact(groundHeight=groundHeight[11], k=510, d=10.7, mu=1, v_eps=0.09),
    headContact(additionalForce=selfWrenches[6,1:3]+gripForce, additionalMoment=selfWrenches[6,4:6]+gripTorque, groundHeight=groundHeight[12], k=0, d=10.7, mu=1, v_eps=0.09),
    rightHipYawLinkContact(groundHeight=groundHeight[13], k=510, d=10.7, mu=1, v_eps=0.09),
    rightHipRollLinkContact(groundHeight=groundHeight[14], k=510, d=10.7, mu=1, v_eps=0.09),
    rightUpperLegContact(additionalForce=selfWrenches[7,1:3], additionalMoment=selfWrenches[7,4:6], groundHeight=groundHeight[15], k=510, d=10.7, mu=1, v_eps=0.09),
    rightLowerLegContact(additionalForce=selfWrenches[8,1:3], additionalMoment=selfWrenches[8,4:6], groundHeight=groundHeight[16], k=510, d=10.7, mu=1, v_eps=0.09),
    rightFootContact(additionalForce=selfWrenches[9,1:3], additionalMoment=selfWrenches[9,4:6], groundHeight=groundHeight[17], k=510, d=10.7, mu=1, v_eps=0.09),
    action=action,
    usePolicyPosition=usePolicyPosition,
    cameraRGB=cameraRGB,
    cameraTimestamp=cameraTimestamp,
    lidarRange=lidarRange,
    lidarValid=lidarValid,
    lidarTimestamp=lidarTimestamp,
    policyPosition=if usePolicyController then controller.positionCommand else policyPosition);
  M.PolicyInterface controller(
    forwardVelocity=forwardVelocity, lateralVelocity=lateralVelocity, steeringRate=steeringRate,
    trunkGyro=plant.trunkGyro, gravityRow=plant.bodyRotation[1,3,:],
    jointPosition=plant.jointPosition, jointVelocity=plant.jointVelocity,
    policyHome=plant.policyJointHome, policyHalfRange=plant.policyJointHalfRange,
    policyAction=policyAction, previousPolicyAction=previousPolicyAction,
    previousCommand=previousCommand, previousPositionCommand=previousPositionCommand,
    hasPreviousPositionCommand=hasPreviousPositionCommand,
    commandAlpha=commandAlpha, actionScale=actionScale,
    headLowpass=headLowpass, legsLowpass=legsLowpass);
equation
  selfOrigins[1,:]=plant.trunkContact.frame_a.r_0;
  selfVelocities[1,:]=plant.trunkContact.v0;
  selfAngularVelocities[1,:]=transpose(plant.trunkContact.frame_a.R.T)*plant.trunkContact.frame_a.R.w;
  selfShapes[1,1:3]=selfOrigins[1,:]+transpose(plant.trunkContact.frame_a.R.T)*(plant.trunkContact.centre[1,:]);
  selfShapes[1,4:6]=selfOrigins[1,:]+transpose(plant.trunkContact.frame_a.R.T)*(plant.trunkContact.centre[2,:]);
  selfShapes[1,7]=plant.trunkContact.radius[1];
  selfOrigins[2,:]=plant.leftUpperLegContact.frame_a.r_0;
  selfVelocities[2,:]=plant.leftUpperLegContact.v0;
  selfAngularVelocities[2,:]=transpose(plant.leftUpperLegContact.frame_a.R.T)*plant.leftUpperLegContact.frame_a.R.w;
  selfShapes[2,1:3]=selfOrigins[2,:]+transpose(plant.leftUpperLegContact.frame_a.R.T)*({.004,.003,.011}*plant.leftUpperLeg.lengthScale);
  selfShapes[2,4:6]=selfOrigins[2,:]+transpose(plant.leftUpperLegContact.frame_a.R.T)*({.015,.032,.012}*plant.leftUpperLeg.lengthScale);
  selfShapes[2,7]=.012*plant.leftUpperLeg.lengthScale;
  selfOrigins[3,:]=plant.leftLowerLegContact.frame_a.r_0;
  selfVelocities[3,:]=plant.leftLowerLegContact.v0;
  selfAngularVelocities[3,:]=transpose(plant.leftLowerLegContact.frame_a.R.T)*plant.leftLowerLegContact.frame_a.R.w;
  selfShapes[3,1:3]=selfOrigins[3,:]+transpose(plant.leftLowerLegContact.frame_a.R.T)*({0,.008,-.011}*plant.leftLowerLeg.lengthScale);
  selfShapes[3,4:6]=selfOrigins[3,:]+transpose(plant.leftLowerLegContact.frame_a.R.T)*({0,.041,-.012}*plant.leftLowerLeg.lengthScale);
  selfShapes[3,7]=.011*plant.leftLowerLeg.lengthScale;
  selfOrigins[4,:]=plant.leftFootContact.frame_a.r_0;
  selfVelocities[4,:]=plant.leftFootContact.v0;
  selfAngularVelocities[4,:]=transpose(plant.leftFootContact.frame_a.R.T)*plant.leftFootContact.frame_a.R.w;
  selfShapes[4,1:3]=selfOrigins[4,:]+transpose(plant.leftFootContact.frame_a.R.T)*({-.021,-.015,-.017});
  selfShapes[4,4:6]=selfOrigins[4,:]+transpose(plant.leftFootContact.frame_a.R.T)*({.006,-.015,-.015});
  selfShapes[4,7]=.013;
  selfOrigins[5,:]=plant.neckLinkContact.frame_a.r_0;
  selfVelocities[5,:]=plant.neckLinkContact.v0;
  selfAngularVelocities[5,:]=transpose(plant.neckLinkContact.frame_a.R.T)*plant.neckLinkContact.frame_a.R.w;
  selfShapes[5,1:3]=selfOrigins[5,:]+transpose(plant.neckLinkContact.frame_a.R.T)*({0,-.011,.014});
  selfShapes[5,4:6]=selfOrigins[5,:]+transpose(plant.neckLinkContact.frame_a.R.T)*({0,-.043,.014});
  selfShapes[5,7]=.012;
  selfOrigins[6,:]=plant.headContact.frame_a.r_0;
  selfVelocities[6,:]=plant.headContact.v0;
  selfAngularVelocities[6,:]=transpose(plant.headContact.frame_a.R.T)*plant.headContact.frame_a.R.w;
  selfShapes[6,1:3]=selfOrigins[6,:]+transpose(plant.headContact.frame_a.R.T)*({.008,0,-.009});
  selfShapes[6,4:6]=selfOrigins[6,:]+transpose(plant.headContact.frame_a.R.T)*({.011,0,-.051});
  selfShapes[6,7]=.029;
  selfOrigins[7,:]=plant.rightUpperLegContact.frame_a.r_0;
  selfVelocities[7,:]=plant.rightUpperLegContact.v0;
  selfAngularVelocities[7,:]=transpose(plant.rightUpperLegContact.frame_a.R.T)*plant.rightUpperLegContact.frame_a.R.w;
  selfShapes[7,1:3]=selfOrigins[7,:]+transpose(plant.rightUpperLegContact.frame_a.R.T)*({-.004,.003,.011}*plant.rightUpperLeg.lengthScale);
  selfShapes[7,4:6]=selfOrigins[7,:]+transpose(plant.rightUpperLegContact.frame_a.R.T)*({-.015,.032,.012}*plant.rightUpperLeg.lengthScale);
  selfShapes[7,7]=.012*plant.rightUpperLeg.lengthScale;
  selfOrigins[8,:]=plant.rightLowerLegContact.frame_a.r_0;
  selfVelocities[8,:]=plant.rightLowerLegContact.v0;
  selfAngularVelocities[8,:]=transpose(plant.rightLowerLegContact.frame_a.R.T)*plant.rightLowerLegContact.frame_a.R.w;
  selfShapes[8,1:3]=selfOrigins[8,:]+transpose(plant.rightLowerLegContact.frame_a.R.T)*({-.008,0,-.011}*plant.rightLowerLeg.lengthScale);
  selfShapes[8,4:6]=selfOrigins[8,:]+transpose(plant.rightLowerLegContact.frame_a.R.T)*({-.041,0,-.012}*plant.rightLowerLeg.lengthScale);
  selfShapes[8,7]=.011*plant.rightLowerLeg.lengthScale;
  selfOrigins[9,:]=plant.rightFootContact.frame_a.r_0;
  selfVelocities[9,:]=plant.rightFootContact.v0;
  selfAngularVelocities[9,:]=transpose(plant.rightFootContact.frame_a.R.T)*plant.rightFootContact.frame_a.R.w;
  selfShapes[9,1:3]=selfOrigins[9,:]+transpose(plant.rightFootContact.frame_a.R.T)*({.021,-.015,-.017});
  selfShapes[9,4:6]=selfOrigins[9,:]+transpose(plant.rightFootContact.frame_a.R.T)*({-.006,-.015,-.015});
  selfShapes[9,7]=.013;
  selfOrigins[10,:]=plant.wheel[1].centre;
  selfVelocities[10,:]=plant.wheel[1].velocity;
  selfAngularVelocities[10,:]=plant.wheel[1].angularVelocity;
  selfShapes[10,1:3]=selfOrigins[10,:]-plant.wheel[1].halfWidth*plant.wheel[1].axis;
  selfShapes[10,4:6]=selfOrigins[10,:]+plant.wheel[1].halfWidth*plant.wheel[1].axis;
  selfShapes[10,7]=plant.wheel[1].radius;
  selfOrigins[11,:]=plant.wheel[2].centre;
  selfVelocities[11,:]=plant.wheel[2].velocity;
  selfAngularVelocities[11,:]=plant.wheel[2].angularVelocity;
  selfShapes[11,1:3]=selfOrigins[11,:]-plant.wheel[2].halfWidth*plant.wheel[2].axis;
  selfShapes[11,4:6]=selfOrigins[11,:]+plant.wheel[2].halfWidth*plant.wheel[2].axis;
  selfShapes[11,7]=plant.wheel[2].radius;
  selfOrigins[12,:]=plant.wheel[3].centre;
  selfVelocities[12,:]=plant.wheel[3].velocity;
  selfAngularVelocities[12,:]=plant.wheel[3].angularVelocity;
  selfShapes[12,1:3]=selfOrigins[12,:]-plant.wheel[3].halfWidth*plant.wheel[3].axis;
  selfShapes[12,4:6]=selfOrigins[12,:]+plant.wheel[3].halfWidth*plant.wheel[3].axis;
  selfShapes[12,7]=plant.wheel[3].radius;
  selfOrigins[13,:]=plant.wheel[4].centre;
  selfVelocities[13,:]=plant.wheel[4].velocity;
  selfAngularVelocities[13,:]=plant.wheel[4].angularVelocity;
  selfShapes[13,1:3]=selfOrigins[13,:]-plant.wheel[4].halfWidth*plant.wheel[4].axis;
  selfShapes[13,4:6]=selfOrigins[13,:]+plant.wheel[4].halfWidth*plant.wheel[4].axis;
  selfShapes[13,7]=plant.wheel[4].radius;
  (internalWrenches,selfContactStatus)=M.SelfContact.loads(selfShapes,selfPairs,selfOrigins,selfVelocities,selfAngularVelocities,selfContactStiffness);
  (obstacleWrenches,obstacleContactStatus)=M.ObstacleContact.loads(selfShapes,selfOrigins,selfVelocities,selfAngularVelocities,obstacleBoxes,obstacleCapsules);
  selfWrenches=internalWrenches+obstacleWrenches;
  groundShapes[1:2,:]=plant.trunkContact.worldSpheres;
  groundShapes[3:3,:]=plant.leftHipYawLinkContact.worldSpheres;
  groundShapes[4:4,:]=plant.leftHipRollLinkContact.worldSpheres;
  groundShapes[5:5,:]=plant.leftUpperLegContact.worldSpheres;
  groundShapes[6:6,:]=plant.leftLowerLegContact.worldSpheres;
  groundShapes[7:7,:]=plant.leftFootContact.worldSpheres;
  groundShapes[8:8,:]=plant.neckLinkContact.worldSpheres;
  groundShapes[9:9,:]=plant.headPitchLinkContact.worldSpheres;
  groundShapes[10:10,:]=plant.headYawLinkContact.worldSpheres;
  groundShapes[11:11,:]=plant.rightHipYawLinkContact.worldSpheres;
  groundShapes[12:12,:]=plant.rightHipRollLinkContact.worldSpheres;
  groundShapes[13:13,:]=plant.rightUpperLegContact.worldSpheres;
  groundShapes[14:14,:]=plant.rightLowerLegContact.worldSpheres;
  groundShapes[15:15,:]=plant.rightFootContact.worldSpheres;
  groundProbe={
    plant.leftSoleContact.frame_a.r_0,
    plant.rightSoleContact.frame_a.r_0,
    plant.trunkContact.frame_a.r_0,
    plant.leftHipYawLinkContact.frame_a.r_0,
    plant.leftHipRollLinkContact.frame_a.r_0,
    plant.leftUpperLegContact.frame_a.r_0,
    plant.leftLowerLegContact.frame_a.r_0,
    plant.leftFootContact.frame_a.r_0,
    plant.neckLinkContact.frame_a.r_0,
    plant.headPitchLinkContact.frame_a.r_0,
    plant.headYawLinkContact.frame_a.r_0,
    plant.headContact.frame_a.r_0,
    plant.rightHipYawLinkContact.frame_a.r_0,
    plant.rightHipRollLinkContact.frame_a.r_0,
    plant.rightUpperLegContact.frame_a.r_0,
    plant.rightLowerLegContact.frame_a.r_0,
    plant.rightFootContact.frame_a.r_0};
  imageCentroid=plant.imageCentroid;
  imageTargetVisible=plant.imageTargetVisible;
  nearestObstacle=plant.nearestObstacle;
  jointPosition=plant.jointPosition;
  jointVelocity=plant.jointVelocity;
  policyJointHome=plant.policyJointHome;
  policyJointHalfRange=plant.policyJointHalfRange;
  commandedPosition=plant.commandedPosition;
  motorTorque=plant.motorTorque;
  estimatedCurrent=plant.estimatedCurrent;
  estimatedTemperature=plant.estimatedTemperature;
  stateOfCharge=plant.stateOfCharge;
  terminalVoltage=plant.terminalVoltage;
  batteryCurrent=plant.batteryCurrent;
  trunkGyro=plant.trunkGyro;
  trunkAcceleration=plant.trunkAcceleration;
  headGyro=plant.headGyro;
  headAcceleration=plant.headAcceleration;
  beakOffset=transpose(plant.head.frame_a.R.T)*{0.0135,0.0224086,-0.0983};
  beakPosition=plant.head.r_0+beakOffset;
  beakVelocity=plant.head.v_0+cross(transpose(plant.head.frame_a.R.T)*plant.head.frame_a.R.w,beakOffset);
  // The rope and flooded-chassis laws are the articulated MicroDuck's (Worlds.Ocean.MicroDuckLoads).
  (gripForce,gripUtilization,gripCapacity,springForce,loadMagnitude,seating)=RumPakStd.Worlds.Outdoor.Ocean.MicroDuckLoads.ropeGrip(
    gripTarget,gripVelocity,beakPosition,beakVelocity,transpose(plant.head.frame_a.R.T)*{0,0,-1},plant.jawLength,gripActive>0.5);
  gripTorque=cross(beakOffset,gripForce);
  waterRelative=plant.trunk.v_0-waterVelocity;
  wetOmega=transpose(plant.trunk.frame_a.R.T)*plant.trunk.frame_a.R.w;
  (waterForce,waterTorque,immersedFraction)=RumPakStd.Worlds.Outdoor.Ocean.MicroDuckLoads.floodedChassis(
    waterHeight,plant.trunk.r_0[3],waterRelative,wetOmega);
  bodyPosition=plant.bodyPosition;
  bodyRotation=plant.bodyRotation;
  cameraOrigin=plant.cameraOrigin;
  cameraToWorld=plant.cameraToWorld;
  lidarOrigin=plant.lidarOrigin;
  lidarToWorld=plant.lidarToWorld;
  score=plant.score;
  fallen=plant.fallen;
  policyObservation=controller.policyObservation;
  filteredCommand=controller.filteredCommand;
  positionCommand=controller.positionCommand;
  poseFallen=if fallen then 1.0 else 0.0;
  normalizedPolicyAction=controller.action;
  clippedPolicyActions=controller.clippedPolicyActions;
  wheelPose[1,:]=cat(1,plant.wheel[1].centre,plant.wheel[1].toWorld[1,:],plant.wheel[1].toWorld[2,:],plant.wheel[1].toWorld[3,:]);
  wheelProbe[1,:]=plant.wheel[1].probe;
  wheelRate[1]=plant.wheel[1].axleRate;
  wheelLoad[1]=plant.wheel[1].normalForce;
  wheelDimensions[1,1]=plant.wheel[1].radius;
  wheelDimensions[1,2]=plant.wheel[1].halfWidth;
  wheelPose[2,:]=cat(1,plant.wheel[2].centre,plant.wheel[2].toWorld[1,:],plant.wheel[2].toWorld[2,:],plant.wheel[2].toWorld[3,:]);
  wheelProbe[2,:]=plant.wheel[2].probe;
  wheelRate[2]=plant.wheel[2].axleRate;
  wheelLoad[2]=plant.wheel[2].normalForce;
  wheelDimensions[2,1]=plant.wheel[2].radius;
  wheelDimensions[2,2]=plant.wheel[2].halfWidth;
  wheelPose[3,:]=cat(1,plant.wheel[3].centre,plant.wheel[3].toWorld[1,:],plant.wheel[3].toWorld[2,:],plant.wheel[3].toWorld[3,:]);
  wheelProbe[3,:]=plant.wheel[3].probe;
  wheelRate[3]=plant.wheel[3].axleRate;
  wheelLoad[3]=plant.wheel[3].normalForce;
  wheelDimensions[3,1]=plant.wheel[3].radius;
  wheelDimensions[3,2]=plant.wheel[3].halfWidth;
  wheelPose[4,:]=cat(1,plant.wheel[4].centre,plant.wheel[4].toWorld[1,:],plant.wheel[4].toWorld[2,:],plant.wheel[4].toWorld[3,:]);
  wheelProbe[4,:]=plant.wheel[4].probe;
  wheelRate[4]=plant.wheel[4].axleRate;
  wheelLoad[4]=plant.wheel[4].normalForce;
  wheelDimensions[4,1]=plant.wheel[4].radius;
  wheelDimensions[4,2]=plant.wheel[4].halfWidth;
  annotation(experiment(StopTime=2,Interval=0.02,Tolerance=1e-5));
end MicroDuckRollerSystem;
