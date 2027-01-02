within Rumoca.LieGroups.SO3;
package EulerSequences
  "Named intrinsic (B) and extrinsic (S) Euler representations; 1=x, 2=y, 3=z"
  package B121 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>For moving x, y, x axes the first turn tilts the y axis used for the second. Set the
middle angle to zero and the two x turns combine into one, so their separate values
cannot be recovered.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{-2,1,3}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S121\">S121</a>.</p>
</html>"));
  package B131 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>A moving x, z, x sequence uses the first x turn to orient the plane of the z turn. The
last x turn leaves the final x axis unchanged. Use that axis to check the effect of
the first two angles.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{-3,2,1}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S131\">S131</a>.</p>
</html>"));
  package B212 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>For moving y, x, y axes, the first and last turns spin about different directions
unless the x turn aligns those axes. Near alignment compare rotation matrices, since
the outer angles are poorly determined.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{2,-1,3}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S212\">S212</a>.</p>
</html>"));
  package B232 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>With moving y, z, y axes the middle z rotation sets the tilt between the initial and
final y axes. The matrix entry at row 2, column 2 is the cosine of that tilt,
independent of both y turns.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{1,-3,2}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S232\">S232</a>.</p>
</html>"));
  package B313 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>This moving z, x, z convention separates an initial azimuth, a tilt about the new x
axis and a final spin about the tilted z axis. At zero tilt only the sum of the outer
angles is observable.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{3,2,-1}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S313\">S313</a>.</p>
</html>"));
  package B323 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>Use moving z, y, z axes to orient a direction and then spin around it. The third
column of the rotation matrix gives the final z direction. Changing the last angle
alone leaves that column fixed.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{1,3,-2}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S323\">S323</a>.</p>
</html>"));
  package B123 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>With moving x, y, z axes, the z turn is about the axis carried by both preceding
rotations. At a middle angle of π/2 the first and last axes coincide. Use
<a href=\"modelica://Rumoca.LieGroups.SO3.Euler.inNonsingularChart\">inNonsingularChart</a>
to check for this loss of one coordinate.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{3.2321,-1.5981,-1}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S321\">S321</a>.</p>
</html>"));
  package B132 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>The moving x, z, y sequence places the z angle second. For matrix R,
<code>R[1,2]</code> equals minus the sine of that angle. A magnitude near one signals
that the outer angles will be hard to separate.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-3.5981,-1,0.2321}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S231\">S231</a>.</p>
</html>"));
  package B213 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>In this moving y, x, z convention, the x turn controls alignment of the first and last
axes. Check the sign of the x angle using <code>R[2,3]</code>, which is minus its
sine.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{2.0981,-2.366,-2}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S312\">S312</a>.</p>
</html>"));
  package B231 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>With moving y, z, x axes the second angle is a z turn. Its sine appears in
<code>R[2,1]</code>. Keeping that entry away from ±1 avoids the singular orientations
of this convention.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-2,3.0981,0.634}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S132\">S132</a>.</p>
</html>"));
  package B312 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>Moving z, x, y axes put the x angle in the middle. Its sine is <code>R[3,2]</code>. A
tilt near ±π/2 can make the recovered z and y angles very sensitive to small changes
in the matrix.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-1.2321,-3,1.866}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S213\">S213</a>.</p>
</html>"));
  package B321 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x}, bodyFixed=true)
    annotation(Documentation(info="<html>
<p>Use yaw, pitch, roll in that order for moving z, y, x axes. The
<a href=\"modelica://Rumoca.LieGroups.SO3.Charts.EulerB321\">local chart</a> uses roll,
pitch, yaw. Reverse the entries when switching conventions. At pitch ±π/2 the two
outer angles cannot be recovered separately.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-3,-0.134,-2.2321}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.S123\">S123</a>.</p>
</html>"));

  package S121 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>Rotate first about fixed x, then fixed y, then the original x again. Even though the
outer axes share a name, a nonzero y turn generally prevents combining the x turns.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{2,-1,3}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B121\">B121</a>.</p>
</html>"));
  package S131 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>The two fixed x rotations surround a fixed z turn. For an input along x, the first
rotation has no effect and the last rotation sets the direction of the component out
of the xy plane.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{3,2,-1}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B131\">B131</a>.</p>
</html>"));
  package S212 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>For fixed y, x, y axes, applying the rotation to the original y direction isolates the
last two turns. With the last turn set to zero the result lies in the yz plane.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{-2,1,3}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B212\">B212</a>.</p>
</html>"));
  package S232 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>A fixed y, z, y sequence first turns the xz plane around y. At a middle turn of π,
increasing both y angles by the same amount leaves the matrix unchanged.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{1,3,-2}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B232\">B232</a>.</p>
</html>"));
  package S313 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>For fixed z, x, z axes, a vector initially along z is unchanged by the first turn. The
x turn tilts it away from z and the last z turn sets its azimuth.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{-3,2,1}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B313\">B313</a>.</p>
</html>"));
  package S323 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>With fixed z, y, z axes, the middle angle sets the tilt of an initially vertical
vector. Its final horizontal projection depends on the last z turn. At zero tilt only
the combined spin remains.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/2,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives <code>{1,-3,2}</code>. Reverse the angle list for the same
rotation with <a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B323\">B323</a>.</p>
</html>"));
  package S123 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>Use fixed x, y, z turns for a sequence of roll, pitch and yaw about the original axes.
At pitch ±π/2 the same matrix admits multiple roll and yaw pairs.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-3,-1.866,1.2321}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B321\">B321</a>.</p>
</html>"));
  package S132 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>Apply x, z and y turns about the original axes. The final fixed y turn preserves the y
component. On a unit x input the output y component equals the sine of the middle z
angle.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-2,-2.0981,2.366}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B231\">B231</a>.</p>
</html>"));
  package S213 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.z}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>In a fixed y, x, z sequence the last turn preserves the z component. Rotate a unit y
vector to check the middle x angle. Its sine appears as the resulting z component.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{2.2321,-3,0.134}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B312\">B312</a>.</p>
</html>"));
  package S231 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>With fixed y, z, x axes a unit y input acquires an x component equal to minus the sine
of the middle z angle. This is unchanged by the final turn about x.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{1.5981,-1,-3.2321}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B132\">B132</a>.</p>
</html>"));
  package S312 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.x, LieGroups.SO3.Euler.Axis.y}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>For fixed z, x, y axes, a unit z vector starts to tilt only on the second turn. Its
final y component is minus the sine of the middle x angle.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-3.0981,-0.634,-2}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B213\">B213</a>.</p>
</html>"));
  package S321 = LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z, LieGroups.SO3.Euler.Axis.y, LieGroups.SO3.Euler.Axis.x}, bodyFixed=false)
    annotation(Documentation(info="<html>
<p>For fixed z, y, x axes the first z turn leaves a vertical vector unchanged. The second
turn contributes an x component equal to the sine of the y angle for a unit z input.
The final x turn preserves it.</p>
<p>For <code>Orientation.angles</code> = {π/2,π/6,−π/2} rad, the matrix applied to
<code>{1,2,3}</code> gives approximately <code>{-0.2321,3.5981,-1}</code>. Reverse the
angle list for the same rotation with
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences.B123\">B123</a>.</p>
</html>"));
  annotation(Documentation(info="<html>
<p>Choose a B prefix for moving body axes or S for fixed space axes. Digits 1, 2 and 3
denote x, y and z. For example, B321 uses body-fixed z, y, x axes. Keep the three
input angles in sequence order in radians.</p>
</html>"));
end EulerSequences;
