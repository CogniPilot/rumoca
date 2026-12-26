within RumPakStd.Entities.RealSenseD415;
model Plant "RealSense D415 camera exposures"
  extends DepthCamera(baseline=0.055,depthFov={65,40},colorFov={69,42});
end Plant;
