within RumPakStd.Entities.F16;
partial model GameProjectile "One pooled game entity at a committed match step. Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use."
  extends Rumoca.Simulation.Robotics.Body;
  parameter Boolean guided=false;
  input Real interval(unit="s");
  input Real east(unit="m"), north(unit="m"), up(unit="m");
  input Real forwardEast, forwardNorth, forwardUp;
  input Real markerEast, markerNorth, markerUp, homing;
  input Real carrierEast=0, carrierNorth=0, carrierUp=0;
  input Real pieceId=1, flaring=0;
  output Real keepMarker, diverted;
  output Real nextEast, nextNorth, nextUp;
  output Real radius(unit="m"), lifetime(unit="s"), points;
protected
  ArcadeMotion step;
equation
  step.interval=interval;
  step.forwardEast=forwardEast;
  step.forwardNorth=forwardNorth;
  step.forwardUp=forwardUp;
  step.markerEast=markerEast;
  step.markerNorth=markerNorth;
  step.markerUp=markerUp;
  step.homing=homing;
  step.carrierEast=carrierEast;
  step.carrierNorth=carrierNorth;
  step.carrierUp=carrierUp;
  step.number=pieceId;
  step.flaring=flaring;
  keepMarker=step.keepMarker;
  diverted=step.diverted;
  step.rocket=if guided then 1 else 0;
  nextEast=step.nextEast;
  nextNorth=step.nextNorth;
  nextUp=step.nextUp;
  radius=step.radius;
  lifetime=step.lifetime;
  points=step.points;
  rendered.pose.r={east+step.dx,north+step.dy,up+step.dz};
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(
    atan2(nextNorth,nextEast),atan2(nextUp,sqrt(nextEast^2+nextNorth^2)),0);
  rendered.nLinks=0;
end GameProjectile;
