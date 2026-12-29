within RumPakStd.Entities.F16;
model LandingGear "Three-wheel spring, damper and tire contact in the airport frame"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  parameter Real stiffness[3](each unit="N/m")={150000,280000,280000};
  parameter Real damping[3](each unit="N.s/m")={52000,48000,48000};
  parameter Real radius[3](each unit="m")=Rig.wheelRadii;
  parameter Real strutTravel[3](each unit="m")=Rig.strutTravel "Simplified compression limits";
  parameter Real centres[3,3](each unit="m")=Rig.pivots[Rig.firstWheelLink:Rig.firstWheelLink+2,:]
    "Extended tire centres in body forward-left-up coordinates";
  input Real position[3](each unit="m") "Centre of gravity in ENU";
  input Real orientation[4] "Body forward-left-up to ENU";
  input Real velocity[3](each unit="m/s") "Body forward-right-down velocity";
  input Real spin[3](each unit="rad/s") "Body forward-right-down angular rate";
  input Real surface[3](each unit="m") "Terrain altitude at each tire centre";
  input Real extension(min=0,max=1);
  input Real steer(unit="rad") "Positive nosewheel steer is right";
  input Real grass[3]=zeros(3) "Fraction of soft ground per wheel";
  input Real brake(min=0,max=1);
  output Real wheelCentre[3,3](each unit="m");
  output Real normalForce[3](each unit="N");
  output Real noseSteer(unit="rad") "Low-speed steering when the nosewheel bears load";
  output Real compression[3](each unit="m") "Approximate strut movement along body up";
  output Real wrench[6] "Force and moment in body forward-right-down coordinates";
  output Real absorbedEnergy[3](each unit="J",each start=0,each fixed=true) "Overload work beyond the suspension limit";
  output Real integrity[3](each min=0,each max=1);

protected
  Real rotation[3,3]=Quat.to_DCM(orientation);
  Real relativeCentre[3,3];
  Real contactArm[3,3];
  Real velocityENU[3]=rotation*{velocity[1],-velocity[2],-velocity[3]};
  Real spinENU[3]=rotation*{spin[1],-spin[2],-spin[3]};
  Real wheelVelocity[3,3], heading[3,3], forward[3,3], lateral[3,3];
  Real longitudinal[3], sideways[3], grip[3], frictionScale[3];
  Real penetration[3](each unit="m");
  Real forceENU[3,3], momentENU[3,3];
  Real resultantForce[3], resultantMoment[3];
  Real groundSpeed(unit="m/s")=sqrt(velocityENU[1]^2+velocityENU[2]^2);
  parameter Real turnAcceleration(unit="m/s2")=2.1 "Taxi assist lateral acceleration target";
  final parameter Real wheelbase(unit="m")=centres[1,1]-centres[2,1];
  Real steeringLimit(unit="rad")=min(24*radiansPerDegree,
    atan(wheelbase*turnAcceleration/max(0.1,groundSpeed^2)))*min(1,max(0,(35-groundSpeed)/10));
  Real steeringDemand=min(1,max(-1,steer/(8*radiansPerDegree)));
  Real steeringServo(start=0,fixed=true);
  Real verticalTravel=max(0.25,rotation[3,3]);
  Real strutForce[3](each unit="N");
  Real bump[3](each unit="m") "Progressive spring near the end of travel";

equation
  for i in 1:3 loop
    relativeCentre[i,:]=rotation*centres[i,:];
    wheelCentre[i,:]=position+relativeCentre[i,:];
    penetration[i]=max(0,surface[i]+radius[i]-wheelCentre[i,3]);
    compression[i]=noEvent(if extension>0.95 then min(strutTravel[i],penetration[i]/verticalTravel) else 0);
    contactArm[i,:]=relativeCentre[i,:]-{0,0,radius[i]-compression[i]*verticalTravel};
    wheelVelocity[i,:]=velocityENU+cross(spinENU,contactArm[i,:]);
    bump[i]=max(0,penetration[i]-0.7*strutTravel[i]*verticalTravel);
    strutForce[i]=noEvent(if extension>0.95 and penetration[i]>0 then
      max(0,stiffness[i]*(penetration[i]+6*bump[i]^2/strutTravel[i])
        -damping[i]*min(1,penetration[i]/0.012)*wheelVelocity[i,3]) else 0);
    der(absorbedEnergy[i])=noEvent(max(0,strutForce[i]-4*stiffness[i]*strutTravel[i])*
      max(0,-wheelVelocity[i,3])*integrity[i]);
    integrity[i]=noEvent(max(0,min(1,(35000-absorbedEnergy[i])/12000)));
    normalForce[i]=integrity[i]*strutForce[i];
    heading[i,:]=rotation*(if i==1 then {cos(noseSteer),-sin(noseSteer),0} else {1,0,0});
    forward[i,:]={heading[i,1],heading[i,2],0}/max(1e-6,sqrt(heading[i,1]^2+heading[i,2]^2));
    lateral[i,:]={-forward[i,2],forward[i,1],0};
    longitudinal[i]=wheelVelocity[i,:]*forward[i,:];
    sideways[i]=wheelVelocity[i,:]*lateral[i,:];
    grip[i]=0.018+0.102*grass[i]+(if i==1 then 0 else 0.60*brake);
    frictionScale[i]=min(1,(0.75-0.12*grass[i])/max(1e-6,sqrt(
      (grip[i]*tanh(longitudinal[i]/0.12))^2+(0.7*tanh(sideways[i]/1.0))^2)));
    forceENU[i,:]=normalForce[i]*({0,0,1}-frictionScale[i]*(
      grip[i]*tanh(longitudinal[i]/0.12)*forward[i,:]+0.7*tanh(sideways[i]/1.0)*lateral[i,:]));
    momentENU[i,:]=cross(contactArm[i,:],forceENU[i,:]);
  end for;
  der(steeringServo)=(steeringDemand-steeringServo)/0.22;
  noseSteer=noEvent(if normalForce[1]>0 then steeringLimit*steeringServo else 0);
  resultantForce=transpose(rotation)*(forceENU[1,:]+forceENU[2,:]+forceENU[3,:]);
  resultantMoment=transpose(rotation)*(momentENU[1,:]+momentENU[2,:]+momentENU[3,:]);
  wrench={resultantForce[1],-resultantForce[2],-resultantForce[3],
    resultantMoment[1],-resultantMoment[2],-resultantMoment[3]};
end LandingGear;
