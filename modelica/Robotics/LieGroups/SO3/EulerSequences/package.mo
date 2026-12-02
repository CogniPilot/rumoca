within Robotics.LieGroups.SO3;
package EulerSequences
  "Named intrinsic (B) and extrinsic (S) Euler representations; 1=x, 2=y, 3=z"
  package B121 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=true);
  package B131 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=true);
  package B212 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=true);
  package B232 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=true);
  package B313 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=true);
  package B323 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=true);
  package B123 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=true);
  package B132 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=true);
  package B213 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=true);
  package B231 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=true);
  package B312 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=true);
  package B321 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=true);

  package S121 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=false);
  package S131 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=false);
  package S212 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=false);
  package S232 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=false);
  package S313 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=false);
  package S323 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=false);
  package S123 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=false);
  package S132 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=false);
  package S213 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.z}, bodyFixed=false);
  package S231 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=false);
  package S312 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y}, bodyFixed=false);
  package S321 = Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, bodyFixed=false);
end EulerSequences;
