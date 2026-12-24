within RumPakStd.Systems;
model TrafficLights "Fixed-time traffic phases for a two-axis junction"
  type Aspect = enumeration(Red, Amber, Green);
  parameter Real clearance(unit="s", min=0.1)=2 "All-red clearance before each green";
  parameter Real greenDuration(unit="s", min=0.1)=20 "Green interval per direction";
  parameter Real amberDuration(unit="s", min=0.1)=3 "Amber interval per direction";
  final parameter Real halfCycle(unit="s")=clearance+greenDuration+amberDuration;
  output Aspect northSouth "Aspect for the north and south approaches";
  output Aspect eastWest "Aspect for the east and west approaches";
protected
  Real cycleTime(unit="s");
equation
  cycleTime=mod(time,2*halfCycle);
  northSouth=if cycleTime < clearance or cycleTime >= halfCycle then Aspect.Red
    else if cycleTime < clearance+greenDuration then Aspect.Green else Aspect.Amber;
  eastWest=if cycleTime < halfCycle+clearance then Aspect.Red
    else if cycleTime < halfCycle+clearance+greenDuration then Aspect.Green else Aspect.Amber;
  annotation(experiment(Interval=0.25), Documentation(info="<html>
<p>Controls a single two-axis junction. Each direction runs through clearance,
green, and amber while the crossing direction stays red. The schedule starts
with an all-red interval and repeats every <code>2*halfCycle</code> seconds.</p>
<p>Instantiate one controller per junction. Connect the aspect outputs to
the hosts or models that consume signal state. See
<a href=\"modelica://RumPakStd.Worlds.City.World\">City</a> and
<a href=\"modelica://RumPakStd.Worlds.CoastalDrive.World\">Coastal Drive</a>
for examples.</p>
</html>"));
end TrafficLights;
