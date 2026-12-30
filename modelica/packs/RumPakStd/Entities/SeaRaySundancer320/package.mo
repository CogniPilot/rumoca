within RumPakStd.Entities;
package SeaRaySundancer320 "Sea Ray Sundancer 320 with twin steerable sterndrives"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href='modelica://RumPakStd.Entities.SeaRaySundancer320.Cruise'>Cruise</a> to compare steering modes on a twin-sterndrive planing
cruiser. The <code>throttleLever</code> runs from -1 astern to
1 ahead. Positive <code>helmLever</code> commands a turn to port.
Set <code>driveMode</code> to 0 for linked drives, 1 for a twin-screw
pivot or 2 for joystick twist. Compare <code>portRPM</code> and
<code>starboardRPM</code> during a low-speed turn.</p>
<p>Trim tabs operate automatically by default. Set <code>autoTabs</code>
to 0 to command <code>portTab</code> and <code>starboardTab</code>
independently from 0 to 12 degrees. The angle outputs show actual tab
motion as the actuators respond.</p>
<p><a href='modelica://RumPakStd.Entities.SeaRaySundancer320.Plant'>Plant</a> uses a full-tank displacement of 6,890 kg and estimates buoyancy in strips
along each side. <a href='modelica://RumPakStd.Entities.SeaRaySundancer320.System'>System</a> samples water elevation at the hull sections and
at each drive. Fuel consumption and water in the bilge change the mass
carried by the boat.</p>
</html>"));
end SeaRaySundancer320;
