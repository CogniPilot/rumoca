within RumPakStd.Worlds.Outdoor.City;
model SignalController "Fixed-time traffic phases for the downtown junction"
  type Aspect = enumeration(Red, Amber, Green);
  parameter Real clearance(unit="s", min=0.1)=2 "All-red clearance before each green";
  parameter Real greenDuration(unit="s", min=0.1)=20;
  parameter Real amberDuration(unit="s", min=0.1)=3;
  final parameter Real halfCycle(unit="s")=clearance+greenDuration+amberDuration;
  output Aspect northSouth;
  output Aspect eastWest;
protected
  Real cycleTime(unit="s");
equation
  cycleTime=mod(time,2*halfCycle);
  northSouth=if cycleTime < clearance or cycleTime >= halfCycle then Aspect.Red
    else if cycleTime < clearance+greenDuration then Aspect.Green else Aspect.Amber;
  eastWest=if cycleTime < halfCycle+clearance then Aspect.Red
    else if cycleTime < halfCycle+clearance+greenDuration then Aspect.Green else Aspect.Amber;
  annotation(experiment(Interval=0.25));
end SignalController;
