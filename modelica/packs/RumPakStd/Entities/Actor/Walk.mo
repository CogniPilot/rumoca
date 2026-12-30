within RumPakStd.Entities.Actor;
model Walk "Walk and turn in a chosen world"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare model PlatformType = Walker,
    system(controlledFacing=true, facing=yaw,
      velocityENU=pace*{cos(yaw),sin(yaw)}));

  input Real stride(min=-1,max=1)=0 "Signed fraction of walking speed";
  input Real turn(min=-1,max=1)=0 "Positive turns left";
  input Real run(min=0,max=1)=0 "Increase pace";
  parameter Real walkSpeed(unit="m/s")=1.6;
  parameter Real runSpeed(unit="m/s")=3.8;
  parameter Real turnRate(unit="rad/s")=1.9;
  output Real speed(unit="m/s")=system.animation.speed;
  output Real distance(unit="m")=system.animation.distance;
  output Real steps=noEvent(floor(2*distance/(.78*system.stature)))
    "Two foot contacts per cycle of the walker's stride animation";
protected
  Real yaw(unit="rad",start=system.spawn.yawENU,fixed=true);
  Real pace(unit="m/s")=stride*(walkSpeed+run*(runSpeed-walkSpeed));
equation
  der(yaw)=turnRate*turn;
end Walk;
