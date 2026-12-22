within RumPakStd.Tests;
model ClockedCameraTests "A moving mount keeps position, orientation and optics at each exposure"
  import Sensors=RumPakStd.Entities.Sensors;
  Sensors.LandingCamera landing(vehiclePosition={time,0,5},vehicleBasis=identity(3),heightAboveSurface=5-5*time);
  Sensors.OpticalFlowCamera opticalFlow(vehiclePosition={time,0,5},vehicleBasis=identity(3));
  Sensors.BoschMicFusion9000.Plant bosch(position={time,0,0},requestedPanRate=1,requestedTiltRate=0,opticalZoom=1+time);
equation
  assert(abs(landing.image.exposurePosition[1]-.01-landing.image.exposureTime)<1e-8,"Landing pose and exposure disagree");
  assert(abs(opticalFlow.image.exposurePosition[1]-.01-opticalFlow.image.exposureTime)<1e-8,"Flow pose and exposure disagree");
  assert(abs(bosch.visible.exposurePosition[1]-bosch.visible.exposureTime)<1e-8,"Bosch visible pose and exposure disagree");
  assert(abs(bosch.thermal.exposurePosition[1]-bosch.thermal.exposureTime)<1e-8,"Bosch thermal pose and exposure disagree");
  assert(abs(bosch.visible.exposureBasis[2,3]-sin(bosch.visible.exposureTime))<1e-7,"Bosch orientation and exposure disagree");
  annotation(experiment(StopTime=1.01,Interval=.01));
end ClockedCameraTests;
