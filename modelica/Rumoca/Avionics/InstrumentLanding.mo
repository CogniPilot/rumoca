within Rumoca.Avionics;
model InstrumentLanding "Geometric front-course localizer and glide-slope indication"
  parameter Real threshold[3](each unit="m") "Runway threshold in east, north, up coordinates";
  parameter Real heading(unit="rad") "Runway travel angle measured counterclockwise from east";
  parameter Real localizerDistance(unit="m") "Along-course distance from threshold to localizer antenna";
  parameter Real glideAngle(unit="rad")=3*Modelica.Constants.pi/180;
  parameter Real crossingHeight(unit="m")=16.1544;
  input Real position[3](each unit="m");
  output Real distance(unit="m") "Distance before the threshold";
  output Real localizer(min=-1,max=1) "Fly-right indication, normalized to full scale";
  output Real glideSlope(min=-1,max=1) "Fly-up indication, normalized to full scale";
  output Real localizerVisible "[0,1] localizer signal validity";
  output Real glideSlopeVisible "[0,1] glide-slope signal validity";
protected
  constant Real radiansPerDegree=Modelica.Constants.pi/180;
  Real fromThreshold[3]=position-threshold;
  Real left=fromThreshold[2]*cos(heading)-fromThreshold[1]*sin(heading);
  Real azimuth=atan2(left,max(1,distance+localizerDistance));
  Real elevation=atan2(fromThreshold[3],max(1,distance+crossingHeight/tan(glideAngle)));
equation
  distance=-fromThreshold[1]*cos(heading)-fromThreshold[2]*sin(heading);
  localizerVisible=if distance>=0 and distance<18*1852 and abs(azimuth)<35*radiansPerDegree then 1 else 0;
  glideSlopeVisible=if localizerVisible>0 and distance<10*1852 and
    abs(azimuth)<8*radiansPerDegree and elevation>0.45*glideAngle and elevation<1.75*glideAngle then 1 else 0;
  localizer=noEvent(min(1,max(-1,azimuth/(2.5*radiansPerDegree))));
  glideSlope=noEvent(min(1,max(-1,(glideAngle-elevation)/(0.7*radiansPerDegree))));
end InstrumentLanding;
