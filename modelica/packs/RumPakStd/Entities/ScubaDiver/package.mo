within RumPakStd.Entities;
package ScubaDiver "Neutrally trimmed recreational diver swimming in a current"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>In <a href='modelica://RumPakStd.Entities.ScubaDiver.Swim'>Swim</a>, change <code>effort</code> to vary the kick and use
<code>turn</code> and <code>pitch</code> to steer. To compare buoyancy
control modes, inflate the vest with positive <code>vestValve</code> or
vent it with a negative value. Return the valve to zero and set
<code>trim</code> to 1 for automatic neutral trim. Watch how vest
<code>volume</code> and <code>climbRate</code> change with depth.</p>
<p><a href='modelica://RumPakStd.Entities.ScubaDiver.Plant'>Plant</a> models an articulated diver in a current. It estimates buoyancy
from submerged body volumes and expanding vest gas. <a href='modelica://RumPakStd.Entities.ScubaDiver.System'>System</a> supplies
contact forces at nine points and updates the dive log once a second.</p>
<p>The cylinder, breathing time, no-stop time and ceiling are simulated
readouts. Do not use them to plan or manage a real dive.</p>
</html>"));
end ScubaDiver;
