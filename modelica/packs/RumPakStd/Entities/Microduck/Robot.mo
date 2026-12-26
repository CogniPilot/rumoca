within RumPakStd.Entities.Microduck;
model Robot "Named MultiBody assembly with editable component defaults"
  import C=RumPakStd.Entities.Microduck.Components;
  import MB=Rumoca.MultiBodyLie;
  parameter Real upperLegLength(unit = "m")=0.042190056700720374;
  parameter Real lowerLegLength(unit = "m")=0.04939635614091388;
  parameter Real hipWidth(unit = "m")=0.035;
  parameter Real footLength(unit = "m")=0.07;
  parameter Real footWidth(unit = "m")=0.04;
  parameter Real jawMass(unit = "kg")=0.005;
  parameter Real jawLength(unit = "m")=0.03;
  parameter Real cameraPeriod(unit = "s")=0.10;
  parameter Integer cameraRows=24;
  parameter Integer cameraColumns=32;
  parameter Boolean positionActuators=false
    "Drive every joint with the MJCF position actuator; electrical telemetry then reads zero";
  parameter Real torqueConstant(unit = "N.m/A")=0.8;
  parameter Real windingResistance(unit = "Ohm")=2;
  parameter Real thermalCapacity(unit = "J/K")=5;
  parameter Real cooling(unit = "W/K")=0.2;
  parameter Real batteryEnergy(unit = "J")=20000;
  parameter Real goal[3](each unit = "m")={0.60,0,0.12};
  input Real floorElevation(unit="m")=0;
  input Real action[15]={0,0,0,0,0,0,0,0,0,-1,0,0,0,0,0};
  input Boolean usePolicyPosition=false;
  input Real policyPosition[15](each unit = "rad")=zeros(15) "Native proposed radians; each servo enforces its physical limits";
  input Real cameraRGB[cameraRows,cameraColumns,3]=zeros(cameraRows,cameraColumns,3) "Rendered RGB supplied by Three.js";
  input Real cameraTimestamp(unit = "s")=0;
  input Real lidarRange[8,8](each unit = "m")=fill(4,8,8) "Rendered ToF slant ranges from Three.js";
  input Boolean lidarValid[8,8]=fill(false,8,8);
  input Real lidarTimestamp(unit = "s")=0;
  output Real imageCentroid[2](each start=0,each fixed=true);
  output Boolean imageTargetVisible(start=false,fixed=true);
  output Real nearestObstacle(unit = "m");
  output Real jointPosition[15](each unit = "rad");
  output Real jointVelocity[15](each unit = "rad/s");
  output Real policyJointHome[14](each unit = "rad") "Servo homes in pretrained policy order";
  output Real policyJointHalfRange[14](each unit = "rad") "Servo half-ranges in pretrained policy order";
  output Real commandedPosition[15](each unit = "rad");
  output Real motorTorque[15](each unit = "N.m");
  output Real estimatedCurrent[15](each unit = "A");
  output Real estimatedTemperature[15](each unit = "K") "Servo winding temperatures";
  output Real stateOfCharge "Battery state of charge";
  output Real terminalVoltage(unit = "V");
  output Real batteryCurrent(unit = "A");
  output Real trunkGyro[3](each unit = "rad/s");
  output Real trunkAcceleration[3](each unit = "m/s2");
  output Real headGyro[3](each unit = "rad/s");
  output Real headAcceleration[3](each unit = "m/s2");
  output Real bodyPosition[15,3](each unit = "m") "Viewer only, not policy input";
  output Real bodyRotation[15,3,3] "Viewer only, not policy input";
  output Real cameraOrigin[3](each unit = "m");
  output Real cameraToWorld[3,3];
  output Real lidarOrigin[3](each unit = "m");
  output Real lidarToWorld[3,3];
  output Real score(start=0,fixed=true) "Privileged reward only";
  output Boolean fallen;
  inner MB.World world(n={0,0,-1},g=9.80665,enableAnimation=false);
  parameter Real initialSite[3](each unit="m")=zeros(3);
  parameter Real initialYaw(unit="rad")=0;
  C.Trunk trunk(angles_start={0,0,initialYaw});
  C.LeftHipYawLink leftHipYawLink;
  C.LeftHipRollLink leftHipRollLink;
  C.LeftUpperLeg leftUpperLeg(length=upperLegLength);
  C.LeftLowerLeg leftLowerLeg(length=lowerLegLength);
  C.LeftFoot leftFoot;
  C.NeckLink neckLink;
  C.HeadPitchLink headPitchLink;
  C.HeadYawLink headYawLink;
  C.Head head(jawMass=jawMass,jawLength=jawLength);
  C.RightHipYawLink rightHipYawLink;
  C.RightHipRollLink rightHipRollLink;
  C.RightUpperLeg rightUpperLeg(length=upperLegLength);
  C.RightLowerLeg rightLowerLeg(length=lowerLegLength);
  C.RightFoot rightFoot;
  C.LeftHipYawMount leftHipYawMount(hipWidth=hipWidth);
  C.LeftHipYawServo leftHipYaw(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[1],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.LeftHipRollMount leftHipRollMount;
  C.LeftHipRollServo leftHipRoll(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[2],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.LeftHipPitchMount leftHipPitchMount;
  C.LeftHipPitchServo leftHipPitch(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[3],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.LeftKneeMount leftKneeMount(upperLegLength=upperLegLength);
  C.LeftKneeServo leftKnee(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[4],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.LeftAnkleMount leftAnkleMount(lowerLegLength=lowerLegLength);
  C.LeftAnkleServo leftAnkle(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[5],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.NeckPitchMount neckPitchMount;
  C.NeckPitchServo neckPitch(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[6],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.HeadPitchMount headPitchMount;
  C.HeadPitchServo headPitch(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[7],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.HeadYawMount headYawMount;
  C.HeadYawServo headYaw(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[8],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.HeadRollMount headRollMount;
  C.HeadRollServo headRoll(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[9],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.RightHipYawMount rightHipYawMount(hipWidth=hipWidth);
  C.RightHipYawServo rightHipYaw(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[11],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.RightHipRollMount rightHipRollMount;
  C.RightHipRollServo rightHipRoll(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[12],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.RightHipPitchMount rightHipPitchMount;
  C.RightHipPitchServo rightHipPitch(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[13],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.RightKneeMount rightKneeMount(upperLegLength=upperLegLength);
  C.RightKneeServo rightKnee(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[14],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.RightAnkleMount rightAnkleMount(lowerLegLength=lowerLegLength);
  C.RightAnkleServo rightAnkle(usePositionTarget=usePolicyPosition,positionTarget=policyPosition[15],vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.JawMount jawMount(jawLength=jawLength);
  C.JawServo jawServo(vSupply=battery.vTerminal,positionActuator=positionActuators);
  C.Jaw jaw(m=jawMass,length=jawLength);
  C.Battery2S battery(affineLoad=true,
    loadConductance=sum(servoLoads.conductance),loadCurrentAtZero=sum(servoLoads.currentAtZero));
  C.TrunkImuMount trunkImu;
  C.HeadImuMount headImu;
  C.CameraMount cameraMount;
  C.TofMount tofMount;
  C.LeftSoleMount leftSole;
  C.RightSoleMount rightSole;
  C.SoleContact leftSoleContact(groundHeight=floorElevation,footLength=footLength,footWidth=footWidth);
  C.SoleContact rightSoleContact(groundHeight=floorElevation,footLength=footLength,footWidth=footWidth);
  C.BodyContact trunkContact(groundHeight=floorElevation,point=trunk.r_CM,radiusValue=0.012);
  C.BodyContact leftHipYawLinkContact(groundHeight=floorElevation,point=leftHipYawLink.r_CM,radiusValue=0.012);
  C.BodyContact leftHipRollLinkContact(groundHeight=floorElevation,point=leftHipRollLink.r_CM,radiusValue=0.012);
  C.BodyContact leftUpperLegContact(groundHeight=floorElevation,point=leftUpperLeg.r_CM,radiusValue=0.012*leftUpperLeg.lengthScale);
  C.BodyContact leftLowerLegContact(groundHeight=floorElevation,point=leftLowerLeg.r_CM,radiusValue=0.012*leftLowerLeg.lengthScale);
  C.BodyContact leftFootContact(groundHeight=floorElevation,point=leftFoot.r_CM,radiusValue=0.012);
  C.BodyContact neckLinkContact(groundHeight=floorElevation,point=neckLink.r_CM,radiusValue=0.012);
  C.BodyContact headPitchLinkContact(groundHeight=floorElevation,point=headPitchLink.r_CM,radiusValue=0.012);
  C.BodyContact headYawLinkContact(groundHeight=floorElevation,point=headYawLink.r_CM,radiusValue=0.012);
  C.BodyContact headContact(groundHeight=floorElevation,point=head.r_CM,radiusValue=0.012);
  C.BodyContact rightHipYawLinkContact(groundHeight=floorElevation,point=rightHipYawLink.r_CM,radiusValue=0.012);
  C.BodyContact rightHipRollLinkContact(groundHeight=floorElevation,point=rightHipRollLink.r_CM,radiusValue=0.012);
  C.BodyContact rightUpperLegContact(groundHeight=floorElevation,point=rightUpperLeg.r_CM,radiusValue=0.012*rightUpperLeg.lengthScale);
  C.BodyContact rightLowerLegContact(groundHeight=floorElevation,point=rightLowerLeg.r_CM,radiusValue=0.012*rightLowerLeg.lengthScale);
  C.BodyContact rightFootContact(groundHeight=floorElevation,point=rightFoot.r_CM,radiusValue=0.012);
protected
  C.ServoSupplyLoad servoLoads[15]={leftHipYaw.supplyLoad,leftHipRoll.supplyLoad,
    leftHipPitch.supplyLoad,leftKnee.supplyLoad,leftAnkle.supplyLoad,
    neckPitch.supplyLoad,headPitch.supplyLoad,headYaw.supplyLoad,headRoll.supplyLoad,
    jawServo.supplyLoad,rightHipYaw.supplyLoad,rightHipRoll.supplyLoad,
    rightHipPitch.supplyLoad,rightKnee.supplyLoad,rightAnkle.supplyLoad};
  final parameter Real startHeight=Entities.Microduck.Mechanics.initialHeight(
    {0,1,2,3,4,5,1,7,8,9,1,11,12,13,14},
    {zeros(3),leftHipYawMount.r,leftHipRollMount.r,leftHipPitchMount.r,leftKneeMount.r,leftAnkleMount.r,neckPitchMount.r,headPitchMount.r,headYawMount.r,headRollMount.r,rightHipYawMount.r,rightHipRollMount.r,rightHipPitchMount.r,rightKneeMount.r,rightAnkleMount.r},
    {{1,0,0,0},Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(leftHipYawMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(leftHipRollMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(leftHipPitchMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(leftKneeMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(leftAnkleMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(neckPitchMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(headPitchMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(headYawMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(headRollMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(rightHipYawMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(rightHipRollMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(rightHipPitchMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(rightKneeMount.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(rightAnkleMount.R_rel.T))},
    {leftHipYaw.n,leftHipRoll.n,leftHipPitch.n,leftKnee.n,leftAnkle.n,neckPitch.n,headPitch.n,headYaw.n,headRoll.n,rightHipYaw.n,rightHipRoll.n,rightHipPitch.n,rightKnee.n,rightAnkle.n},
    {leftHipYaw.home,leftHipRoll.home,leftHipPitch.home,leftKnee.home,leftAnkle.home,neckPitch.home,headPitch.home,headYaw.home,headRoll.home,rightHipYaw.home,rightHipRoll.home,rightHipPitch.home,rightKnee.home,rightAnkle.home},
    {6,15},
    {leftSole.r,rightSole.r},
    {Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(leftSole.R_rel.T)),Rumoca.LieGroups.SO3.Dcm.to_Quat(transpose(rightSole.R_rel.T))},
    footLength/2,
    footWidth/2,
    0.003
  );
  Real goalDistance;
initial equation
  trunk.r_0=initialSite+{0,0,startHeight};
  trunk.v_0=zeros(3);
  trunk.w_a=zeros(3);
  assert(upperLegLength>=0.042190056700720374*0.7 and upperLegLength<=0.042190056700720374*1.3 and lowerLegLength>=0.04939635614091388*0.7 and lowerLegLength<=0.04939635614091388*1.3,"Leg design outside tutorial bounds");
  assert(hipWidth>=0.025 and hipWidth<=0.06 and footLength>=0.04 and footLength<=0.10,"Body design outside tutorial bounds");
equation
  policyJointHome={leftHipYaw.home,leftHipRoll.home,leftHipPitch.home,leftKnee.home,
    leftAnkle.home,neckPitch.home,headPitch.home,headYaw.home,headRoll.home,
    rightHipYaw.home,rightHipRoll.home,rightHipPitch.home,rightKnee.home,rightAnkle.home};
  policyJointHalfRange=0.5*{leftHipYaw.maximum-leftHipYaw.minimum,
    leftHipRoll.maximum-leftHipRoll.minimum,leftHipPitch.maximum-leftHipPitch.minimum,
    leftKnee.maximum-leftKnee.minimum,leftAnkle.maximum-leftAnkle.minimum,
    neckPitch.maximum-neckPitch.minimum,headPitch.maximum-headPitch.minimum,
    headYaw.maximum-headYaw.minimum,headRoll.maximum-headRoll.minimum,
    rightHipYaw.maximum-rightHipYaw.minimum,rightHipRoll.maximum-rightHipRoll.minimum,
    rightHipPitch.maximum-rightHipPitch.minimum,rightKnee.maximum-rightKnee.minimum,
    rightAnkle.maximum-rightAnkle.minimum};
  Connections.root(trunk.frame_a.R);
  connect(trunk.frame_a,leftHipYawMount.frame_a);
  connect(leftHipYawMount.frame_b,leftHipYaw.frame_a);
  connect(leftHipYaw.frame_b,leftHipYawLink.frame_a);
  leftHipYaw.action=action[1];
  connect(leftHipYawLink.frame_a,leftHipRollMount.frame_a);
  connect(leftHipRollMount.frame_b,leftHipRoll.frame_a);
  connect(leftHipRoll.frame_b,leftHipRollLink.frame_a);
  leftHipRoll.action=action[2];
  connect(leftHipRollLink.frame_a,leftHipPitchMount.frame_a);
  connect(leftHipPitchMount.frame_b,leftHipPitch.frame_a);
  connect(leftHipPitch.frame_b,leftUpperLeg.frame_a);
  leftHipPitch.action=action[3];
  connect(leftUpperLeg.frame_a,leftKneeMount.frame_a);
  connect(leftKneeMount.frame_b,leftKnee.frame_a);
  connect(leftKnee.frame_b,leftLowerLeg.frame_a);
  leftKnee.action=action[4];
  connect(leftLowerLeg.frame_a,leftAnkleMount.frame_a);
  connect(leftAnkleMount.frame_b,leftAnkle.frame_a);
  connect(leftAnkle.frame_b,leftFoot.frame_a);
  leftAnkle.action=action[5];
  connect(trunk.frame_a,neckPitchMount.frame_a);
  connect(neckPitchMount.frame_b,neckPitch.frame_a);
  connect(neckPitch.frame_b,neckLink.frame_a);
  neckPitch.action=action[6];
  connect(neckLink.frame_a,headPitchMount.frame_a);
  connect(headPitchMount.frame_b,headPitch.frame_a);
  connect(headPitch.frame_b,headPitchLink.frame_a);
  headPitch.action=action[7];
  connect(headPitchLink.frame_a,headYawMount.frame_a);
  connect(headYawMount.frame_b,headYaw.frame_a);
  connect(headYaw.frame_b,headYawLink.frame_a);
  headYaw.action=action[8];
  connect(headYawLink.frame_a,headRollMount.frame_a);
  connect(headRollMount.frame_b,headRoll.frame_a);
  connect(headRoll.frame_b,head.frame_a);
  headRoll.action=action[9];
  connect(trunk.frame_a,rightHipYawMount.frame_a);
  connect(rightHipYawMount.frame_b,rightHipYaw.frame_a);
  connect(rightHipYaw.frame_b,rightHipYawLink.frame_a);
  rightHipYaw.action=action[11];
  connect(rightHipYawLink.frame_a,rightHipRollMount.frame_a);
  connect(rightHipRollMount.frame_b,rightHipRoll.frame_a);
  connect(rightHipRoll.frame_b,rightHipRollLink.frame_a);
  rightHipRoll.action=action[12];
  connect(rightHipRollLink.frame_a,rightHipPitchMount.frame_a);
  connect(rightHipPitchMount.frame_b,rightHipPitch.frame_a);
  connect(rightHipPitch.frame_b,rightUpperLeg.frame_a);
  rightHipPitch.action=action[13];
  connect(rightUpperLeg.frame_a,rightKneeMount.frame_a);
  connect(rightKneeMount.frame_b,rightKnee.frame_a);
  connect(rightKnee.frame_b,rightLowerLeg.frame_a);
  rightKnee.action=action[14];
  connect(rightLowerLeg.frame_a,rightAnkleMount.frame_a);
  connect(rightAnkleMount.frame_b,rightAnkle.frame_a);
  connect(rightAnkle.frame_b,rightFoot.frame_a);
  rightAnkle.action=action[15];
  connect(head.frame_a,jawMount.frame_a);
  connect(jawMount.frame_b,jawServo.frame_a);
  connect(jawServo.frame_b,jaw.frame_a);
  jawServo.action=action[10];
  jointPosition={leftHipYaw.phi,leftHipRoll.phi,leftHipPitch.phi,leftKnee.phi,leftAnkle.phi,neckPitch.phi,headPitch.phi,headYaw.phi,headRoll.phi,jawServo.phi-0.08726646259971647,rightHipYaw.phi,rightHipRoll.phi,rightHipPitch.phi,rightKnee.phi,rightAnkle.phi};
  jointVelocity={leftHipYaw.w,leftHipRoll.w,leftHipPitch.w,leftKnee.w,leftAnkle.w,neckPitch.w,headPitch.w,headYaw.w,headRoll.w,jawServo.w,rightHipYaw.w,rightHipRoll.w,rightHipPitch.w,rightKnee.w,rightAnkle.w};
  commandedPosition={leftHipYaw.target,leftHipRoll.target,leftHipPitch.target,leftKnee.target,leftAnkle.target,neckPitch.target,headPitch.target,headYaw.target,headRoll.target,jawServo.target-0.08726646259971647,rightHipYaw.target,rightHipRoll.target,rightHipPitch.target,rightKnee.target,rightAnkle.target};
  motorTorque={leftHipYaw.torque,leftHipRoll.torque,leftHipPitch.torque,leftKnee.torque,leftAnkle.torque,neckPitch.torque,headPitch.torque,headYaw.torque,headRoll.torque,jawServo.torque,rightHipYaw.torque,rightHipRoll.torque,rightHipPitch.torque,rightKnee.torque,rightAnkle.torque};
  bodyPosition[1,:]=trunk.r_0;
  bodyRotation[1,:,:]=transpose(trunk.frame_a.R.T);
  connect(trunk.frame_a,trunkContact.frame_a);
  trunkContact.v0=trunk.v_0;
  bodyPosition[2,:]=leftHipYawLink.r_0;
  bodyRotation[2,:,:]=transpose(leftHipYawLink.frame_a.R.T);
  connect(leftHipYawLink.frame_a,leftHipYawLinkContact.frame_a);
  leftHipYawLinkContact.v0=leftHipYawLink.v_0;
  bodyPosition[3,:]=leftHipRollLink.r_0;
  bodyRotation[3,:,:]=transpose(leftHipRollLink.frame_a.R.T);
  connect(leftHipRollLink.frame_a,leftHipRollLinkContact.frame_a);
  leftHipRollLinkContact.v0=leftHipRollLink.v_0;
  bodyPosition[4,:]=leftUpperLeg.r_0;
  bodyRotation[4,:,:]=transpose(leftUpperLeg.frame_a.R.T);
  connect(leftUpperLeg.frame_a,leftUpperLegContact.frame_a);
  leftUpperLegContact.v0=leftUpperLeg.v_0;
  bodyPosition[5,:]=leftLowerLeg.r_0;
  bodyRotation[5,:,:]=transpose(leftLowerLeg.frame_a.R.T);
  connect(leftLowerLeg.frame_a,leftLowerLegContact.frame_a);
  leftLowerLegContact.v0=leftLowerLeg.v_0;
  bodyPosition[6,:]=leftFoot.r_0;
  bodyRotation[6,:,:]=transpose(leftFoot.frame_a.R.T);
  connect(leftFoot.frame_a,leftFootContact.frame_a);
  leftFootContact.v0=leftFoot.v_0;
  bodyPosition[7,:]=neckLink.r_0;
  bodyRotation[7,:,:]=transpose(neckLink.frame_a.R.T);
  connect(neckLink.frame_a,neckLinkContact.frame_a);
  neckLinkContact.v0=neckLink.v_0;
  bodyPosition[8,:]=headPitchLink.r_0;
  bodyRotation[8,:,:]=transpose(headPitchLink.frame_a.R.T);
  connect(headPitchLink.frame_a,headPitchLinkContact.frame_a);
  headPitchLinkContact.v0=headPitchLink.v_0;
  bodyPosition[9,:]=headYawLink.r_0;
  bodyRotation[9,:,:]=transpose(headYawLink.frame_a.R.T);
  connect(headYawLink.frame_a,headYawLinkContact.frame_a);
  headYawLinkContact.v0=headYawLink.v_0;
  bodyPosition[10,:]=head.r_0;
  bodyRotation[10,:,:]=transpose(head.frame_a.R.T);
  connect(head.frame_a,headContact.frame_a);
  headContact.v0=head.v_0;
  bodyPosition[11,:]=rightHipYawLink.r_0;
  bodyRotation[11,:,:]=transpose(rightHipYawLink.frame_a.R.T);
  connect(rightHipYawLink.frame_a,rightHipYawLinkContact.frame_a);
  rightHipYawLinkContact.v0=rightHipYawLink.v_0;
  bodyPosition[12,:]=rightHipRollLink.r_0;
  bodyRotation[12,:,:]=transpose(rightHipRollLink.frame_a.R.T);
  connect(rightHipRollLink.frame_a,rightHipRollLinkContact.frame_a);
  rightHipRollLinkContact.v0=rightHipRollLink.v_0;
  bodyPosition[13,:]=rightUpperLeg.r_0;
  bodyRotation[13,:,:]=transpose(rightUpperLeg.frame_a.R.T);
  connect(rightUpperLeg.frame_a,rightUpperLegContact.frame_a);
  rightUpperLegContact.v0=rightUpperLeg.v_0;
  bodyPosition[14,:]=rightLowerLeg.r_0;
  bodyRotation[14,:,:]=transpose(rightLowerLeg.frame_a.R.T);
  connect(rightLowerLeg.frame_a,rightLowerLegContact.frame_a);
  rightLowerLegContact.v0=rightLowerLeg.v_0;
  bodyPosition[15,:]=rightFoot.r_0;
  bodyRotation[15,:,:]=transpose(rightFoot.frame_a.R.T);
  connect(rightFoot.frame_a,rightFootContact.frame_a);
  rightFootContact.v0=rightFoot.v_0;
  estimatedCurrent=if positionActuators then zeros(15) else {leftHipYaw.motorCurrent,leftHipRoll.motorCurrent,leftHipPitch.motorCurrent,leftKnee.motorCurrent,leftAnkle.motorCurrent,neckPitch.motorCurrent,headPitch.motorCurrent,headYaw.motorCurrent,headRoll.motorCurrent,jawServo.motorCurrent,rightHipYaw.motorCurrent,rightHipRoll.motorCurrent,rightHipPitch.motorCurrent,rightKnee.motorCurrent,rightAnkle.motorCurrent};
  estimatedTemperature=if positionActuators then zeros(15) else {leftHipYaw.windingTemperature,leftHipRoll.windingTemperature,leftHipPitch.windingTemperature,leftKnee.windingTemperature,leftAnkle.windingTemperature,neckPitch.windingTemperature,headPitch.windingTemperature,headYaw.windingTemperature,headRoll.windingTemperature,jawServo.windingTemperature,rightHipYaw.windingTemperature,rightHipRoll.windingTemperature,rightHipPitch.windingTemperature,rightKnee.windingTemperature,rightAnkle.windingTemperature}-fill(273.15,15);
  batteryCurrent=sum(servoLoads.current);
  battery.iLoad=batteryCurrent;
  terminalVoltage=if positionActuators then 0 else battery.vTerminal;
  stateOfCharge=if positionActuators then 0 else battery.soc;
  connect(leftFoot.frame_a,leftSole.frame_a);
  connect(rightFoot.frame_a,rightSole.frame_a);
  connect(leftSole.frame_b,leftSoleContact.frame_a);
  connect(rightSole.frame_b,rightSoleContact.frame_a);
  leftSoleContact.v0=transpose(leftSole.frame_b.R.T)*leftSole.frame_b.v;
  rightSoleContact.v0=transpose(rightSole.frame_b.R.T)*rightSole.frame_b.v;
  connect(trunk.frame_a,trunkImu.frame_a);
  connect(head.frame_a,headImu.frame_a);
  connect(head.frame_a,cameraMount.frame_a);
  connect(head.frame_a,tofMount.frame_a);
  trunkGyro=trunkImu.frame_b.R.w;
  headGyro=headImu.frame_b.R.w;
  trunkAcceleration=trunkImu.R_rel.T*Entities.Microduck.Sensors.specificForce(trunk.frame_a.R.T,trunk.a_0,trunk.w_a,trunk.frame_a.a[1:3],trunkImu.r);
  headAcceleration=headImu.R_rel.T*Entities.Microduck.Sensors.specificForce(head.frame_a.R.T,head.a_0,head.w_a,head.frame_a.a[1:3],headImu.r);
  cameraOrigin=cameraMount.frame_b.r_0;
  cameraToWorld=transpose(cameraMount.frame_b.R.T);
  lidarOrigin=tofMount.frame_b.r_0;
  lidarToWorld=transpose(tofMount.frame_b.R.T);
  when sample(0,cameraPeriod) then
    (imageCentroid,imageTargetVisible)=Entities.Microduck.Vision.redCentroid(cameraRGB);
  end when;
  nearestObstacle=min({if lidarValid[i,j] then lidarRange[i,j] else 4 for i in 1:8,j in 1:8});
  goalDistance=sqrt((trunk.r_0[1]-goal[1])^2+(trunk.r_0[2]-goal[2])^2+1e-8);
  fallen=trunk.r_0[3]-floorElevation<0.5*startHeight;
  der(score)=(if fallen then -5 else exp(-8*goalDistance)+0.1)-0.01*sum({motorTorque[i]^2 for i in 1:15});
  annotation(experiment(StopTime=2,Interval=0.02,Tolerance=1e-5));
end Robot;
