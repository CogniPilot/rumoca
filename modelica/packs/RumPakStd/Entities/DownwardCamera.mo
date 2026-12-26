within RumPakStd.Entities;
partial model DownwardCamera "Downward-facing sensor with a forward-left-up airframe mount"
  parameter Integer frameRate(min=1) "Frames per second";
  parameter Integer width(min=1);
  parameter Integer height(min=1);
  parameter Boolean level=false "Keep the optical axis vertical and preserve aircraft heading";
  parameter Real bodyOffset[3](each unit="m")={.01,0,-.06};
  input Real vehiclePosition[3](each unit="m");
  input Real vehicleBasis[3,3] "Forward-left-up body basis in world coordinates";
  CameraExposure image(frameRate=frameRate,width=width,height=height);
protected
  Real verticalFov(unit="rad");
  Real heading[3];
  Real right[3];
  Real forward[3];
  Real down[3];
  Real horizontalForward[3];
  Real focal;
equation
  horizontalForward={vehicleBasis[1,1],vehicleBasis[2,1],0};
  heading=if horizontalForward*horizontalForward > 1e-12 then
    horizontalForward/sqrt(horizontalForward*horizontalForward) else {0,1,0};
  forward=if level then {0,0,-1} else -vehicleBasis[:,3];
  down=if level then -heading else -vehicleBasis[:,1];
  right=cross(down,forward);
  focal=height/(2*tan(verticalFov/2));
  image.position=vehiclePosition+vehicleBasis*bodyOffset;
  image.cameraToWorld=transpose({right,down,forward});
  image.intrinsics={focal,focal,width/2,height/2};
end DownwardCamera;
