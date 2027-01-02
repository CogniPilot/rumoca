within Rumoca.GNSS.Examples;
model OpenSky "Dated GPS observation example with an unobstructed horizon"
  ReferenceReceiver gps(origin=Rumoca.Geodesy.GeodeticOrigin(latitude_deg=40.428,
    longitude_deg=-86.913,altitude_m=183),antennaEnu={0,0,1.5},samplePeriod=60);
  annotation(experiment(StopTime=900,Interval=60),
    Documentation(info="<html>
<p>The antenna sits 1.5 m above the local origin. The experiment spans 900 s with a 60 s
sampling period. Inspect <code>gps.navigation</code> for the five values reported per
satellite at each sample.</p>
</html>"));
end OpenSky;
