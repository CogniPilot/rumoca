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
  input Real incidence(unit="rad")=0 "Airframe angle of attack";
  input Real lighterMainLoad(unit="N")=0;
  input Real speedBrakeCommand(min=0,max=1)=0 "Aerodynamic brake command";
  input Real gearCommand(min=0,max=1)=1 "Gear extension";
  input Real canopyCommand(min=0,max=1)=0 "Canopy opening fraction";
  input Real trueAirspeed(unit="m/s")=0;
  input Real altitudeMSL(unit="m")=0;
  input Real bank(unit="rad")=0;
  input Real pitch(unit="rad")=0;
  input Real trueHeading(unit="rad")=0 "Clockwise from true north";
  input Real enginePower(min=0,max=100)=0 "Engine power state, percent";
  input Real noseWheelSteer(unit="rad")=0 "Positive steering points right";
  input Real strutCompression[3](each unit="m")=zeros(3);

  output Real speedBrakeAngle(unit="rad",start=0,fixed=true);
  output Real gearExtension;
  output Real flapExtension(start=flapStart,fixed=true);
  output Real leadingEdgeAngle(unit="rad",start=-2*radiansPerDegree,fixed=true);
  output Real flaperonAngles[2](each unit="rad") "Left and right, positive down";
  output Real canopyOpening(start=canopyStart,fixed=true);

protected
  Real airframeRotation[3,3];
  Real angle[linkCount](each unit="rad");
  Real hingeRotation[linkCount,4];
  Real attitudePitch[4];
  Real noseWheelYaw[4];
  Real hingePosition[linkCount,3];
  Real localRotation[linkCount,4];
  Real gearTravel(start=gearStart,fixed=true);
  Real bayOpening, doorLead, doorSettle;
  Real strutTravel;
  Real filteredIncidence(unit="rad",start=0,fixed=true);
  Real leadingDemand(unit="rad"), flapDemand;
  Real densityBase, machSquared, equivalentKnots;

equation
  der(gearTravel)=min(0.34,max(-0.34,5*(min(1,max(0,gearCommand))-gearTravel)));
  strutTravel=min(1,max(0,(gearTravel-0.18)/0.64));
  gearExtension=strutTravel^2*(3-2*strutTravel);
  doorLead=min(1,max(0,gearTravel/0.17));
  doorSettle=min(1,max(0,(gearTravel-0.82)/0.18));
  bayOpening=doorLead^2*(3-2*doorLead)*(1-0.24*doorSettle^2*(3-2*doorSettle));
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
  der(canopyOpening)=(min(1,max(0,canopyCommand))-canopyOpening)/0.75;

  rendered.pose.r=positionENU;
  rendered.pose.q=Quat.normalize(orientationENU);
  rendered.nLinks=linkCount;
  airframeRotation=Quat.to_DCM(rendered.pose.q);

  angle={
    leadingEdgeAngle,leadingEdgeAngle,
    -flaperonAngles[1],-flaperonAngles[2],
    -elevatorDeflection,-elevatorDeflection,-rudderDeflection,
    Rig.foldAngles[1]*(1-gearExtension),Rig.foldAngles[2]*(1-gearExtension),Rig.foldAngles[3]*(1-gearExtension),
    1.50*bayOpening,1.37*bayOpening,1.37*bayOpening,
    -1.17*canopyOpening,
    0.75*Modelica.Constants.pi*(2*min(1,max(0,trueAirspeed/Rig.airspeedLimit))-1),
    0.75*Modelica.Constants.pi*(2*min(1,max(0,altitudeMSL/Rig.altitudeLimit))-1),
    -bank,-trueHeading,
    0.75*Modelica.Constants.pi*(2*min(1,max(0,enginePower/100))-1),
    Modelica.Constants.pi/2*(1-gearExtension),
    Modelica.Constants.pi/2*(1-gearExtension),
    Modelica.Constants.pi/2*(1-gearExtension),speedBrakeAngle,speedBrakeAngle};
  attitudePitch={cos(pitch/2),0,-sin(pitch/2),0};
  noseWheelYaw={cos(noseWheelSteer/2),0,0,-sin(noseWheelSteer/2)};
  for i in 1:linkCount loop
    hingeRotation[i,:]=cat(1,{cos(angle[i]/2)},Rig.axes[i,:]*sin(angle[i]/2)/sqrt(sum(Rig.axes[i,:].^2)));
    rendered.linkPose[i,:]=cat(1,positionENU+airframeRotation*hingePosition[i,:],
      Quat.product(rendered.pose.q,localRotation[i,:]));
  end for;
  for i in 23:24 loop
    hingePosition[i,:]=Rig.pivots[i,:];
    localRotation[i,:]=hingeRotation[i,:];
  end for;
  for i in 1:19 loop
    hingePosition[i,:]=Rig.pivots[i,:]+{0,0,if i>=8 and i<=10 then strutCompression[min(3,max(1,i-7))] else 0};
    localRotation[i,:]=if i==Rig.attitudeLink then Quat.product(hingeRotation[i,:],attitudePitch) else hingeRotation[i,:];
  end for;
  for i in 1:3 loop
    hingePosition[Rig.firstWheelLink+i-1,:]=hingePosition[i+7,:]+Quat.to_DCM(hingeRotation[i+7,:])*
      (Rig.pivots[Rig.firstWheelLink+i-1,:]-Rig.pivots[i+7,:]);
    localRotation[Rig.firstWheelLink+i-1,:]=Quat.product(hingeRotation[i+7,:],
      Quat.product(hingeRotation[Rig.firstWheelLink+i-1,:],if i==1 then noseWheelYaw else {1,0,0,0}));
  end for;
  annotation(Documentation(info="<html><p>The exterior publishes rigid hinge poses for the leading-edge flaps, flaperons, stabilators, rudder, landing gear, and gear doors. The gear, flap, and canopy inputs affect the exterior animation. Instrument poses display true airspeed, altitude above mean sea level, roll and pitch, true heading, and engine power.</p></html>"));
end Exterior;
