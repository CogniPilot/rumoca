within RumPakStd.Worlds.Ocean;
model SurfaceProbe "The sea's elevation at points an entity gives: wind waves and wakes sampled every 0.1 s and blended, plus swell"
  outer RumPakStd.Worlds.Ocean.FleetWater world;
  parameter Integer n(min=1)=1 "Number of points";
  input Real position[n,2] "East and north of each point [m]";
  output Real elevation[n] "Sea elevation at each point, tide excluded [m]";
  Real incident[n];
  discrete Real sampled[n](each start=0,each fixed=true),prior[n](each start=0,each fixed=true);
equation
  for i in 1:n loop
    incident[i]=world.boatWater.surface+(1-world.waterFraction)*prior[i]+world.waterFraction*sampled[i]
      +world.swell[1]*sin(world.swell[2]+position[i,:]*world.swell[3:4]);
    elevation[i]=Harbor.jettySurface(position[i,1],position[i,2],incident[i],world.boatWater.tide,
      world.windBearing,time+world.seaClockOffset,world.landing.deck)-world.boatWater.surface;
  end for;
  when sample(0,.1) then
    for i in 1:n loop
      sampled[i]=Rumoca.Marine.Environment.elevationAt(world.waves.height,position[i,1]-world.waves.driftE,
        position[i,2]-world.waves.driftN,world.waves.period);
    end for;
    prior=if initial() then sampled else pre(sampled);
  end when;
  annotation(Documentation(info="<html>
<p>Provide an inner <a href=\"modelica://RumPakStd.Worlds.Ocean.FleetWater\">FleetWater</a>
named <code>world</code>. Each row of <code>position</code> gives east and north in
metres. The default is a single point. Elevations are in metres with tide excluded.
The probe blends successive 0.1 s wind-wave and wake samples and adds the travelling
swell.</p>
</html>"));
end SurfaceProbe;
