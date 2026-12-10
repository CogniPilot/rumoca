within Rumoca.GNSS.Examples;
model OpenSky "Dated GPS observation example with an unobstructed horizon"
  ReferenceReceiver gps(origin=Rumoca.Geodesy.GeodeticOrigin(latitude_deg=40.428,
    longitude_deg=-86.913,altitude_m=183),antennaEnu={0,0,1.5},samplePeriod=60);
  annotation(experiment(StopTime=900,Interval=60));
end OpenSky;
