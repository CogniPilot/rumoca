within Rumoca.Systems.Sensors.BoschMicFusion9000;
model Plant "Upright PTZ pose and full-frame visible and thermal intrinsics"
  import MIC = Rumoca.Vision.Sensors.MicFusion9000;
  extends Rumoca.Vision.Sensors.MicFusion9000.UprightMount;
  input Real opticalZoom(unit="1", min=1, max=30) "Actual visible focal length divided by its wide-end value";
  output Real visibleK[4](each unit="1") "Visible fx, fy, cx, cy in native pixels";
  output Real thermalK[4](each unit="1") "Thermal fx, fy, cx, cy in native pixels";
equation
  visibleK = MIC.visibleIntrinsics(opticalZoom);
  thermalK = MIC.thermalIntrinsics();
end Plant;
