within RumPakStd.Entities;
partial model DepthCamera "Mounted stereo depth and color exposure pair"
  extends Rumoca.Simulation.Robotics.MountedEntity;
  parameter Integer width(min=1)=1280;
  parameter Integer height(min=1)=720;
  parameter Integer frameRate(min=1)=30 "Paired exposures per simulated second";
  parameter Real baseline(unit="m") "Left to right stereo separation";
  parameter Real depthFov[2](each unit="deg") "Nominal horizontal and vertical depth field";
  parameter Real colorFov[2](each unit="deg") "Nominal horizontal and vertical RGB field";
  parameter Real depthUnits(unit="m")=0.001 "Metres per integer depth unit";
  parameter Real colorOffset[3](each unit="m")=zeros(3) "RGB origin from left imager in mount FLU";
  parameter Real colorRotation[3,3]=identity(3) "RGB optical frame into depth optical frame";
  parameter Real depthK[4]={width/(2*tan(depthFov[1]*Modelica.Constants.pi/360)),
    height/(2*tan(depthFov[2]*Modelica.Constants.pi/360)),width/2,height/2};
  parameter Real colorK[4]={width/(2*tan(colorFov[1]*Modelica.Constants.pi/360)),
    height/(2*tan(colorFov[2]*Modelica.Constants.pi/360)),width/2,height/2};
  output CameraExposure.Frame depth=depthSensor.frame;
  output CameraExposure.Frame color=colorSensor.frame;
  output Real rightPosition[3](each unit="m") "Right stereo imager in ENU";
protected
  CameraExposure depthSensor(frameRate=frameRate,width=width,height=height);
  CameraExposure colorSensor(frameRate=frameRate,width=width,height=height);
  Real basis[3,3];
equation
  rendered.nLinks=0;
  basis=Rumoca.LieGroups.SO3.Quat.to_DCM(rendered.pose.q);
  depthSensor.position=rendered.pose.r;
  depthSensor.cameraToWorld=basis*[0,0,1;-1,0,0;0,-1,0];
  depthSensor.intrinsics=depthK;
  rightPosition=depthSensor.position+baseline*depthSensor.cameraToWorld[:,1];
  colorSensor.position=depthSensor.position+basis*colorOffset;
  colorSensor.cameraToWorld=depthSensor.cameraToWorld*colorRotation;
  colorSensor.intrinsics=colorK;
  annotation(Documentation(info="<html><p>Connect the parent rendered port to mount. The origin is the left depth imager. Both optical frames point right, down and forward. Override the nominal pinholes and coincident color origin with device calibration for registration. A renderer supplies pixels from the latched exposures. This model does not simulate noise, shutter readout or stereo matching.</p></html>"));
end DepthCamera;
