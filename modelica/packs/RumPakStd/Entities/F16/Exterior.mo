within RumPakStd.Entities.F16;
model Exterior "Animated F-16 exterior and flight instruments"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  extends Rumoca.Simulation.Robotics.Body(rendered(final maxLinks=linkCount));

  final parameter Integer linkCount=Rig.linkCount;
  parameter Real gearStart(min=0,max=1)=1 "Initial extension, 1 when fully down";
  parameter Real flapStart(min=0,max=1)=1 "Initial symmetric trailing-edge deployment";
  parameter Real canopyStart(min=0,max=1)=0 "Initial fraction of canopy opening";
  input Real positionENU[3](each unit="m")=zeros(3);
  input Real orientationENU[4]={1,0,0,0} "Scalar-first body-FLU-to-ENU quaternion";
  input Real aileronDeflection(unit="rad")=0 "Stevens–Lewis sign, positive produces a left roll";
  input Real elevatorDeflection(unit="rad")=0 "Stabilator deflection";
  input Real rudderDeflection(unit="rad")=0 "Positive produces a right yaw";
  input Real flapCommand(min=0,max=1)=0 "ALT FLAPS switch, normal or extend";
  input Real verticalSpeed(unit="m/s")=0 "Positive up";
  input Real incidence(unit="rad")=0 "Airframe angle of attack";
  input Real lighterMainLoad(unit="N")=0;
  input Real speedBrakeCommand(min=0,max=1)=0 "Aerodynamic brake command";
  input Real gearCommand(min=0,max=1)=1 "Gear extension";
  input Real stickRight(min=-1,max=1)=0 "Pilot lateral stick input before augmentation";
  input Real stickForward(min=-1,max=1)=0 "Pilot longitudinal stick input before augmentation";
  input Real leverPosition(min=0,max=1)=0;
  input Real canopyCommand(min=0,max=1)=0 "Canopy opening fraction";
  input Real trueAirspeed(unit="m/s")=0;
  input Real altitudeMSL(unit="m")=0;
  input Real bank(unit="rad")=0;
  input Real pitch(unit="rad")=0;
  input Real trueHeading(unit="rad")=0 "Clockwise from true north";
  parameter Real spoolStart=0;
  input Real engineLit(min=0,max=1)=0;
  input Real enginePower(min=0,max=100)=0 "Engine power state, percent";
  input Real noseWheelSteer(unit="rad")=0 "Positive steering points right";
  input Real strutCompression[3](each unit="m")=zeros(3);

  output Real speedBrakeAngle(unit="rad",start=0,fixed=true);
  output Real gearExtension;
  output Real gearMotion(min=0,max=1) "Hydraulic flow, including the door sequence";
  output Real gearLocked "One at either travel stop";
  output Real flapExtension(start=flapStart,fixed=true);
  output Real leadingEdgeAngle(unit="rad",start=-2*radiansPerDegree,fixed=true);
  output Real flaperonAngles[2](each unit="rad") "Left and right, positive down";
  output Real spool(unit="1",start=spoolStart,fixed=true) "Visual engine spool fraction";
  output Real shaftAngle(unit="rad",start=0,fixed=true);
  output Real canopyOpening(start=canopyStart,fixed=true);

protected
  Real airframeRotation[3,3];
  Real angle[Rig.firstBrace-1](each unit="rad");
  Real hingeRotation[Rig.firstBrace-1,4];
  Real restAxis[3,3], braceAxis[3,3];
  Real attitudePitch[4];
  Real noseWheelYaw[4];
  Real hingePosition[linkCount,3];
  Real localRotation[linkCount,4];
  Real gearRate(unit="1/s");
  Real gearTravel(start=gearStart,fixed=true);
  Real bayOpening, doorLead;
  Real sweepAngle(unit="rad",start=0,fixed=true);
  Real strutTravel;
  Real filteredIncidence(unit="rad",start=0,fixed=true);
  Real leadingDemand(unit="rad"), flapDemand;
  Real densityBase, machSquared, equivalentKnots;

equation
  gearRate=min(0.34,max(-0.34,5*(min(1,max(0,gearCommand))-gearTravel)));
  der(gearTravel)=gearRate;
  gearLocked=noEvent(if (gearTravel<0.007 or gearTravel>0.993) and abs(gearRate)<0.04 then 1 else 0);
  gearMotion=(1-gearLocked)*abs(gearRate)/0.34;
  strutTravel=min(1,max(0,(gearTravel-0.18)/0.64));
  gearExtension=strutTravel^2*(3-2*strutTravel);
  doorLead=min(1,max(0,gearTravel/0.17));
  bayOpening=doorLead^2*(3-2*doorLead);
  der(speedBrakeAngle)=noEvent(min(1.05,max(-1.05,10*(
    speedBrakeCommand*(60-17*gearExtension)*radiansPerDegree-speedBrakeAngle))));
  // Use the same temperature and density approximations as Dynamics.flightLoads.
  densityBase=max(0.01,1-0.703e-5*altitudeMSL/metresPerFoot);
  equivalentKnots=trueAirspeed*densityBase^2.07*(3600/1852);
  machSquared=(trueAirspeed/metresPerFoot)^2/(1.4*1716.3*noEvent(
    if altitudeMSL>35000*metresPerFoot then 390 else 519*densityBase));
  der(filteredIncidence)=7.25*(incidence-filteredIncidence);
  leadingDemand=noEvent(if lighterMainLoad>100 then -2*radiansPerDegree else
    min(25*radiansPerDegree,max(-2*radiansPerDegree,1.38*(2*incidence-filteredIncidence)
      +(1.45-9.05*0.7*machSquared)*radiansPerDegree)));
  der(leadingEdgeAngle)=(leadingDemand-leadingEdgeAngle)/0.12;
  flapDemand=noEvent(min(1,max(gearCommand,flapCommand))*min(1,max(0,(370-equivalentKnots)/130)));
  der(flapExtension)=(flapDemand-flapExtension)/0.30;
  flaperonAngles[1]=noEvent(max(-23*radiansPerDegree,min(20*radiansPerDegree,
    20*radiansPerDegree*flapExtension-aileronDeflection)));
  flaperonAngles[2]=noEvent(max(-23*radiansPerDegree,min(20*radiansPerDegree,
    20*radiansPerDegree*flapExtension+aileronDeflection)));
  der(spool)=(engineLit*(0.44+0.0056*enginePower)-spool)/
    noEvent(if engineLit>0.5 then 1.15 else 2.1);
  der(shaftAngle)=940*spool;
  // Retain a readable highlight on the swept blades between video frames.
  // The unwrapped shaft phase selects the exposure independently of frame rate.
  der(sweepAngle)=noEvent(min(940*spool,1.6+2.1*spool));
  der(canopyOpening)=(min(1,max(0,canopyCommand))-canopyOpening)/0.75;

  rendered.pose.r=positionENU;
  rendered.pose.q=Quat.normalize(orientationENU);
  rendered.nLinks=linkCount;
  airframeRotation=Quat.to_DCM(rendered.pose.q);

  angle={
    leadingEdgeAngle,leadingEdgeAngle,
    -flaperonAngles[1],-flaperonAngles[2],
    -elevatorDeflection+Rig.tailMix*aileronDeflection,
    -elevatorDeflection-Rig.tailMix*aileronDeflection,-rudderDeflection,
    Rig.foldAngles[1]*(1-gearExtension),Rig.foldAngles[2]*(1-gearExtension),Rig.foldAngles[3]*(1-gearExtension),
    Rig.doorAngles[1]*bayOpening,Rig.doorAngles[2]*bayOpening,Rig.doorAngles[3]*bayOpening,
    -Rig.canopyStop*canopyOpening,
    0.75*Modelica.Constants.pi*(2*min(1,max(0,trueAirspeed/Rig.airspeedLimit))-1),
    0.75*Modelica.Constants.pi*(2*min(1,max(0,altitudeMSL/Rig.altitudeLimit))-1),
    -bank,-trueHeading,
    0.75*Modelica.Constants.pi*(2*min(1,max(0,enginePower/100))-1),
    Modelica.Constants.pi/2*(1-gearExtension),
    Modelica.Constants.pi/2*(1-gearExtension),
    Modelica.Constants.pi/2*(1-gearExtension),speedBrakeAngle,speedBrakeAngle,
    0.105*stickForward,0.74*leverPosition-0.32,sweepAngle,sweepAngle,
    speedBrakeAngle,speedBrakeAngle};
  attitudePitch={cos(pitch/2),0,-sin(pitch/2),0};
  noseWheelYaw={cos(noseWheelSteer/2),0,0,-sin(noseWheelSteer/2)};
  for i in 1:Rig.firstBrace-1 loop
    hingeRotation[i,:]=cat(1,{cos(angle[i]/2)},Rig.axes[i,:]*sin(angle[i]/2)/sqrt(sum(Rig.axes[i,:].^2)));
  end for;
  for i in 1:linkCount loop
    rendered.linkPose[i,:]=cat(1,positionENU+airframeRotation*hingePosition[i,:],
      Quat.product(rendered.pose.q,localRotation[i,:]));
  end for;
  hingePosition[Rig.incidenceLink,:]=Rig.pivots[Rig.incidenceLink,:]+
    // Park the index inside its housing below 20 kt, where the airflow
    // direction is unreliable during taxi.
    {noEvent(if trueAirspeed<20*1852/3600 then 0.036 else 0),0,
      Rig.pointerTravel*noEvent(min(1,max(-1,(incidence/radiansPerDegree-15)/20)))};
  hingePosition[Rig.climbLink,:]=Rig.pivots[Rig.climbLink,:]+
    {0,0,Rig.pointerTravel*noEvent(min(1,max(-1,verticalSpeed*60/(6000*metresPerFoot))))};
  localRotation[Rig.incidenceLink,:]={1,0,0,0};
  localRotation[Rig.climbLink,:]={1,0,0,0};
  for i in 23:Rig.firstBrace-1 loop
    hingePosition[i,:]=Rig.pivots[i,:];
    localRotation[i,:]=if i==25 then
      Quat.product(hingeRotation[i,:],{cos(0.042*stickRight),sin(0.042*stickRight),0,0})
      else hingeRotation[i,:];
  end for;
  for i in 1:19 loop
    hingePosition[i,:]=Rig.pivots[i,:]+{0,0,if i>=9 and i<=10 then strutCompression[min(3,max(1,i-7))] else 0};
    localRotation[i,:]=if i==Rig.attitudeLink then
      Quat.product({cos(Rig.attitudeTilt/2),0,sin(Rig.attitudeTilt/2),0},
        Quat.product(hingeRotation[i,:],attitudePitch)) else hingeRotation[i,:];
  end for;
  for i in 1:3 loop
    // The barrel stays pinned inside the well. The rod end follows the
    // compressing and folding strut. Both share the same changing axis.
    hingePosition[Rig.firstBrace+i-1,:]=Rig.pivots[Rig.firstBrace+i-1,:];
    hingePosition[Rig.firstBrace+i+2,:]=hingePosition[i+7,:]+Quat.to_DCM(hingeRotation[i+7,:])*
      (Rig.pivots[Rig.firstBrace+i+2,:]-Rig.pivots[i+7,:]);
    restAxis[i,:]=Rig.pivots[Rig.firstBrace+i+2,:]-Rig.pivots[Rig.firstBrace+i-1,:];
    braceAxis[i,:]=hingePosition[Rig.firstBrace+i+2,:]-hingePosition[Rig.firstBrace+i-1,:];
    localRotation[Rig.firstBrace+i-1,:]=Quat.normalize(cat(1,
      {sqrt(sum(restAxis[i,:].^2)*sum(braceAxis[i,:].^2))+sum(restAxis[i,:].*braceAxis[i,:])},
      cross(restAxis[i,:],braceAxis[i,:])));
    localRotation[Rig.firstBrace+i+2,:]=localRotation[Rig.firstBrace+i-1,:];
    hingePosition[Rig.firstWheelLink+i-1,:]=hingePosition[i+7,:]+Quat.to_DCM(hingeRotation[i+7,:])*
      (Rig.pivots[Rig.firstWheelLink+i-1,:]-Rig.pivots[i+7,:]+
        {0,0,if i==1 then strutCompression[1] else 0});
    localRotation[Rig.firstWheelLink+i-1,:]=Quat.product(hingeRotation[i+7,:],
      Quat.product(hingeRotation[Rig.firstWheelLink+i-1,:],if i==1 then noseWheelYaw else {1,0,0,0}));
  end for;
  annotation(Documentation(info="<html><p>The exterior publishes rigid hinge poses for the leading-edge flaps, flaperons, stabilators, rudder, landing gear, and gear doors. The gear, flap, and canopy inputs affect the exterior animation. Instrument poses display true airspeed, altitude above mean sea level, roll and pitch, true heading, and engine power.</p></html>"));
end Exterior;
