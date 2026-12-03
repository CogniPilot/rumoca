within Rumoca.Vision.Features;
model D435HarrisFeatures
  import D435ImageProfile = Rumoca.Vision.Sensors.D435ImageProfile;
  import HarrisNativeFrame = Rumoca.Vision.Features.HarrisNativeFrame;

  extends HarrisNativeFrame(height=D435ImageProfile.height,width=D435ImageProfile.width);
end D435HarrisFeatures;
