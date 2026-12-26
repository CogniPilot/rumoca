within RumPakStd.Entities.RealSenseD435;
model Plant "RealSense D435 camera exposures"
  import Profile = Rumoca.Vision.Sensors.D435ImageProfile;
  extends DepthCamera(baseline=0.050,depthFov={87,58},colorFov={69,42},
    width=Profile.width,height=Profile.height,depthUnits=Profile.depthUnits);
end Plant;
