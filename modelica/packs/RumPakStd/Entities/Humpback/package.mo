within RumPakStd.Entities;
package Humpback "Ten-metre humpback with a hinged caudal peduncle and oscillating hydrofoils"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>The ten-metre whale has a hinged tail and oscillating flukes. <a href='modelica://RumPakStd.Entities.Humpback.Plant'>Plant</a>
computes thrust and fin lift from motion relative to the water and the
immersed area. The torso and tail have separate inertia and contact loads,
and the tail drive has torque and power limits.</p>
<p>Run <a href='modelica://RumPakStd.Entities.Humpback.Swim'>Swim</a> with <code>patrol</code> set to 1 to observe the automatic
dive cycle. For manual swimming set it to 0, use <code>pitch</code> to
aim the head and <code>effort</code> to vary the stroke. Raising
<code>breach</code> above 0.5 starts a timed dive and ascent request.
The trajectory depends on the resulting forces and the available depth.</p>
<p>Compare <code>thrust</code> with <code>climbRate</code> and
<code>blowhole</code>. The last signal is the blowhole elevation in the
world frame, so compare it with the local water surface.</p>
</html>"));
end Humpback;
