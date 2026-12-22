within RumPakStd.Entities.Sensors;
model LandingCamera "Heading-stabilized downward camera for landing targets"
  extends DownwardCamera(frameRate=10,width=120,height=120,level=true);
  input Real heightAboveSurface(unit="m")=1;
  parameter Real closeHeight(unit="m")=.72;
  parameter Real normalFov(unit="rad")=82*Modelica.Constants.pi/180;
  parameter Real closeFov(unit="rad")=122*Modelica.Constants.pi/180;
equation
  verticalFov=if heightAboveSurface<closeHeight then closeFov else normalFov;
end LandingCamera;
