within RumPakStd.Entities.BoschMicFusion9000;
model Plant "Upright PTZ pose and full-frame visible and thermal intrinsics"
  import MIC = Rumoca.Vision.Sensors.MicFusion9000;
  extends Rumoca.Vision.Sensors.MicFusion9000.UprightMount;
  input Real opticalZoom(unit="1", min=1, max=30) "Actual visible focal length divided by its wide-end value";
  input Real position[3](each unit="m")=zeros(3);
  input Real mountToWorld[3,3]=identity(3) "Upright mount basis, x forward, y left, z up";
  parameter Integer visibleFrameRate(min=1,max=60)=30 "Frames per second";
  output Real visibleK[4](each unit="1") "Visible fx, fy, cx, cy in native pixels";
  output Real thermalK[4](each unit="1") "Thermal fx, fy, cx, cy in native pixels";
  CameraExposure visible(frameRate=visibleFrameRate,width=MIC.visibleSize[1],height=MIC.visibleSize[2]);
  CameraExposure thermal(frameRate=integer(MIC.thermalFrameRate),width=MIC.thermalSize[1],height=MIC.thermalSize[2]);
protected
  Real right[3];
  Real forward[3];
  Real cameraBasis[3,3];
equation
  visibleK = MIC.visibleIntrinsics(opticalZoom);
  thermalK = MIC.thermalIntrinsics();
  forward={cos(tilt)*cos(pan),cos(tilt)*sin(pan),sin(tilt)};
  right={sin(pan),-cos(pan),0};
  cameraBasis=mountToWorld*transpose({right,cross(forward,right),forward});
  visible.position=position;
  visible.cameraToWorld=cameraBasis;
  visible.intrinsics=visibleK;
  thermal.position=position;
  thermal.cameraToWorld=cameraBasis;
  thermal.intrinsics=thermalK;
end Plant;
