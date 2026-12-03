within Rumoca.Vision.Features;
model D435FastFeatures
  import D435ImageProfile = Rumoca.Vision.Sensors.D435ImageProfile;
  import FastNativeFrame = Rumoca.Vision.Features.FastNativeFrame;

  extends FastNativeFrame(height=D435ImageProfile.height,width=D435ImageProfile.width,
    channels=D435ImageProfile.colorChannels);
end D435FastFeatures;
