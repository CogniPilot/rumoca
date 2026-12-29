within RumPakStd.Entities.Cubs2;
model Plant "Sport Cub S 2 with MultiBodyLie dynamics, coupled wheel and airframe contacts"
  import Mechanics=Rumoca.MultiBodyLie;
  import Quat=Rumoca.LieGroups.SO3.Quat;
  extends Rumoca.RigidBody.Flight.FixedWingAerodynamics(span=Rig.span);

  parameter Real vehicle_mass(unit="kg")=0.065;
  parameter Real gravity(unit="m/s2")=9.81;
  parameter Real Jx(unit="kg.m2")=8e-4, Jy(unit="kg.m2")=1.2e-3;
  parameter Real Jz(unit="kg.m2")=1.8e-3, Jxz(unit="kg.m2")=1e-4;
  parameter Real launchSite[3](each unit="m")=zeros(3);
  parameter Real p_start[3](each unit="m")=launchSite+{0,0,-Rig.minCorner[3]};
  parameter Real q_start[4]={1,0,0,0} "Scalar-first body to ENU";
  parameter Real v_b_start[3](each unit="m/s")=zeros(3);
  parameter Real omega_start[3](each unit="rad/s")=zeros(3);
  parameter Real ground_wn(unit="rad/s")=72 "Tyre and strut compliance";
  parameter Real ground_zeta=0.85;
  parameter Real disable_gf=0 "Set to one for free flight without contacts";
  parameter Integer nObstacles(min=0)=0;
  input Real floorElevation(unit="m")=0 "Uniform field for standalone controller experiments";
  input Real ground[Rig.probeCount]=fill(floorElevation,Rig.probeCount);
  input Real boxes[nObstacles,7]=zeros(nObstacles,7);
  input Real boxVelocity[nObstacles,3]=zeros(nObstacles,3);

  output Real position[3](each unit="m",start=p_start,each fixed=true);
  output Real velocity[3](each unit="m/s") "ENU";
  output Real quat[4],R[3,3] "Normalized orientation and body to ENU rotation";
  output Real gyro[3](each unit="rad/s",start=omega_start,each fixed=true);
  output Real v_b[3](each unit="m/s",start=v_b_start,each fixed=true);
  output Real up_body[3],a_b[3] "World up and specific acceleration in body axes";
  output Real probePosition[Rig.probeCount,3];
  output Real contactWrench[6] "Body torque then force from scenery and terrain";
  output Real wheelSpeed[3](each unit="m/s"),support[3](each unit="N");
protected
  Real axle[Rig.probeCount,3];
  Real attitude[4](start=q_start,each fixed=true);
  parameter Real tensor[3,3]=[Jx,0,Jxz; 0,Jy,0; Jxz,0,Jz];
  parameter Real inertia[6,6]=Mechanics.Math.spatialInertia(vehicle_mass,zeros(3),tensor);
  parameter Real central[2,6]=Mechanics.ArticulatedBody.centralInertia(tensor);
  Real freeAcceleration[6],effort[6],offsets[Rig.probeCount,3];
  Rumoca.Simulation.Systems.CoupledSurfaceContacts contacts(
    rotation=R,inertia=inertia,speed=cat(1,gyro,v_b),freeAcceleration=freeAcceleration,
    enabled=disable_gf<0.5,solverReference={1/ground_wn,ground_zeta},
    axle=axle,friction=cat(1,fill({0.72,0},3),fill({0.42,0.42},Rig.probeCount-3)),
    final nProbes=Rig.probeCount,final nObstacles=nObstacles,
    position=position,offsets=offsets,radii=Rig.probeRadii,
    enclosure=Rig.boundsRadius,terrain=ground,boxes=boxes,boxVelocity=boxVelocity);
equation
  quat=Quat.normalize(attitude);
  R=Quat.to_DCM(quat);
  up_body=R[3,:];
  velocity=R*v_b;
  airVelocity=v_b-transpose(R)*windENU;
  rates=gyro;
  offsets=Rig.probeCentres*transpose(R);
  for i in 1:Rig.probeCount loop
    probePosition[i,:]=position+offsets[i,:];
    axle[i,:]=if i<=2 then {0,1,0} elseif i==3 then
      {-sin(rud_rad),cos(rud_rad),0} else zeros(3);
  end for;
  wheelSpeed=contacts.rollingSpeed[1:3];
  support=contacts.normalLoad[1:3];
  contactWrench=inertia*(contacts.acceleration-freeAcceleration);
  effort=(1-disable_aero)*cat(1,M_aero,F_aero)+cat(1,zeros(3),F_thrust);
  a_b=(effort[4:6]+contactWrench[4:6])/vehicle_mass;
  freeAcceleration=Mechanics.ArticulatedBody.centeredAcceleration(
    cat(1,gyro,v_b),vehicle_mass,central,-gravity*up_body,effort);
  der(position)=velocity;
  der(attitude)=Quat.kinematics(attitude,gyro);
  der(gyro)=contacts.acceleration[1:3];
  der(v_b)=contacts.acceleration[4:6];
end Plant;
