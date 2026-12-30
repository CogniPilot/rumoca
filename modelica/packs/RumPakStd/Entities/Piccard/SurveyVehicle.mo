within RumPakStd.Entities.Piccard;
model SurveyVehicle "The Piccard submarine with its onboard camera, sonar, mapping and navigation"
  replaceable function beamRange=Rumoca.Marine.Sensors.clearRay constrainedby Rumoca.Marine.Sensors.BeamRange;
  extends Rumoca.Simulation.Robotics.Body;
  extends Plant(sensor=sensorFrame,elevationRanges=elev,navigationUp=estimate[3],
    navigationUpValid=if estimate[9]>0 then 1 else 0);
  parameter Real surveyAtStartup=1 "Enable mapping when the pilot leaves idleCamera at its default";
  input Real imagingSonar(start=0) "Request a sonar ping independently of optical acquisition and mapping";
  input Real idleCamera(start=0) "Camera and mapping mode: -1 active, 0 use startup setting, 1 idle";
  final parameter Real beams[1017,3]=Perception.directions();
  discrete output Real sensorFrame[91](each start=0,each fixed=true),elev[100](each start=0,each fixed=true),
    image[864](each start=0,each fixed=true),estimate[21](each start=0,each fixed=true),
    keyframes[48,180](each start=0,each fixed=true),features[24,5](each start=0,each fixed=true),ping[65,32](each start=0,each fixed=true);
protected
  discrete Real previousGyro[3](each start=0,each fixed=true);
equation
  rendered.pose.r=position;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(orientation);
  rendered.nLinks=0;
  when sample(0,.2) then
    previousGyro=gyroAngle;
    (sensorFrame,elev,image,estimate,keyframes,features,ping)=Perception.sampleFrame(function beamRange(),time,
      cat(1,position,orientation,velocity,{yawRate,pressure},specificForce,(gyroAngle-pre(previousGyro))/.2),
      beams,zeros(1017),0,pre(image),pre(estimate),pre(keyframes),idleCamera<surveyAtStartup-.5,
      idleCamera<surveyAtStartup-.5,idleCamera<surveyAtStartup-.5 or manual<.5 or imagingSonar>.5,carrierFix);
  end when;
end SurveyVehicle;
