within RumPakStd.Entities.Sensors;
model OpticalFlowCamera "Clocked raw image input for a down-looking optical-flow sensor"
  extends DownwardCamera(frameRate=50,width=35,height=35);
  parameter Real fieldOfView(unit="rad")=42*Modelica.Constants.pi/180;
equation
  verticalFov=fieldOfView;
end OpticalFlowCamera;
