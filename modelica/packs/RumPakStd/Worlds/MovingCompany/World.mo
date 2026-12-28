within RumPakStd.Worlds.MovingCompany;
model World "An indoor stair flight with a turning landing and a level approach"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    final nData=5*(stepCount+turnCount+1),
    redeclare function air = stillAir,
    redeclare function terrain = ground,
    redeclare function surface = ground,
    final nObstacles=stepCount+turnCount+1,
    final obstacles=Layout.blocks(stepCount,rise,run,width,depth,span,turnCount,
      if route<0 then -1 else 1,abs(route)>=3));
  parameter Integer route(min=-4,max=4)=0
    "0 straight, 1 elbow, 2 return, 3 offset, 4 three turns. Negate to mirror"
    annotation(Evaluate=true);
  final parameter Integer turnCount=if abs(route)==4 then 3 else min(2,abs(route))
    annotation(Evaluate=true);
  parameter Integer stepCount(min=turnCount+1)=Flight.count annotation(Evaluate=true);
  parameter Real rise(unit="m",min=0.01)=2*Flight.steps[1,6];
  parameter Real run(unit="m",min=0.01)=2*Flight.steps[1,4];
  parameter Real width(unit="m",min=0.01)=2*Flight.steps[1,5];
  parameter Real depth(unit="m",min=0.01)=2*Layout.landing[1,4];
  parameter Real span(unit="m",min=0.01)=2*Layout.landing[1,5];
  parameter Real cartonSize[3](each unit="m",each min=0.01)=Layout.cartonSize;
  parameter Real cartonMass(unit="kg",min=0.01)=Layout.cartonMass;
  final parameter Real yaw=if abs(route)==2 then Modelica.Constants.pi else
    (if abs(route)==1 or abs(route)==4 then sign(route)*Modelica.Constants.pi/2 else 0);
  final parameter Real offset=depth/2-(Layout.landing[1,1]+Layout.landing[1,4]-Layout.pickup[1]);
  final parameter Real cartonCenter[3]={obstacles[nObstacles,1]+offset*cos(yaw),
    obstacles[nObstacles,2]+offset*sin(yaw),stepCount*rise+cartonSize[3]/2};
  final parameter Real inertia[3](each unit="kg.m2")=cartonMass/12*
    {cartonSize[2]^2+cartonSize[3]^2,cartonSize[1]^2+cartonSize[3]^2,cartonSize[1]^2+cartonSize[2]^2}
    "Principal inertias for a uniformly packed carton";
  function stillAir = Rumoca.Simulation.Core.Fields.Still;
  function ground
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Layout.elevation(r[1],r[2],data);
  end ground;
equation
  for i in 1:nObstacles loop
    for j in 1:5 loop
      data[5*(i-1)+j]=obstacles[i,j];
    end for;
  end for;
  annotation(Documentation(info="<html><p>The flight and turning landing are static solids. The origin lies at the first riser. The payload parameters describe a separate movable carton. The final riser and landing always share a top surface.</p></html>"));
end World;
