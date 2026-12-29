within RumPakStd.Entities;
block CameraExposure "Pinhole exposure stamped and latched on the simulation clock"
  record Frame "Snapshot of the most recent exposure"
    Integer frameNumber;
    Real exposureTime(unit="s");
    Real nextExposureTime(unit="s");
    Real exposurePosition[3](each unit="m");
    Real exposureBasis[3,3];
    Real exposureIntrinsics[4];
  end Frame;
  output Frame frame=Frame(frameNumber,exposureTime,nextExposureTime,
    exposurePosition,exposureBasis,exposureIntrinsics);
  parameter Integer frameRate(min=1)=30 "Frames per second";
  parameter Integer width(min=1)=120;
  parameter Integer height(min=1)=120;
  input Real position[3](each unit="m") "Camera origin in world coordinates";
  input Real cameraToWorld[3,3] "Camera basis in world coordinates, x right, y down, z forward";
  input Real intrinsics[4] "fx, fy, cx, cy in pixels from the top-left image edge";
  output Integer frameNumber "Zero before the first exposure";
  output Real exposureTime(unit="s");
  output Real nextExposureTime(unit="s");
  discrete output Real exposurePosition[3](each unit="m");
  discrete output Real exposureBasis[3,3];
  discrete output Real exposureIntrinsics[4];
protected
  Rumoca.Vision.Sensors.ExposureClock clock(schedulingRate=frameRate, frameRate=frameRate);
equation
  frameNumber=clock.frameCount;
  exposureTime=frameNumber*(1.0/frameRate);
  nextExposureTime=clock.nextExposureTime;
  when {initial(), change(frameNumber)} then
    exposurePosition=position;
    exposureBasis=cameraToWorld;
    exposureIntrinsics=intrinsics;
  end when;
end CameraExposure;
