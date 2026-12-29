within RumPakStd.Entities;
package Piccard "Six-degree-of-freedom Piccard survey submarine"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href='modelica://RumPakStd.Entities.Piccard.Dive'>Dive</a> to pilot the survey submarine. With <code>route</code> at 0,
command translation with <code>surge</code>, <code>sway</code> and
<code>climb</code>, and yaw with <code>turn</code>. Set <code>route</code>
to 1 to follow a <a href='modelica://RumPakStd.Entities.Piccard.SurveyRoute'>SurveyRoute</a> circuit. The default plan stays near the
launch point when no survey map is supplied.</p>
<p>Compare <code>depth</code>, measured down from the water surface, with
<code>heightAboveTerrain</code>, measured up from the bed at the body
origin. Both can change as the vehicle crosses a sloping bed in waves.</p>
<p><a href='modelica://RumPakStd.Entities.Piccard.Plant'>Plant</a> resolves six degrees of freedom with ballast, thrusters and
battery loads. The standard session uses one current sample for the hull
and measures the water surface separately at each of the six propulsors.
For a smaller test, simulate <a href='modelica://RumPakStd.Entities.Piccard.PiccardStationHoldExample'>PiccardStationHoldExample</a> to check how
the controller counters a prescribed current, responds to yaw and
disengages the motors.</p>
</html>"));
end Piccard;
