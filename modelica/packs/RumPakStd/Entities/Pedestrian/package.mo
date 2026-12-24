within RumPakStd.Entities;
package Pedestrian "Kinematic people for populated scenes"
  extends Modelica.Icons.Package;
  constant Integer linkCount=10 "Torso, head, left thigh, shin, upper arm, forearm, then the right limbs";
  record AnimationState "Presentation state for an in-place skinned character"
    Real distance(unit="m") "Distance actually walked";
    Real speed(unit="m/s") "Ground speed after collision response";
    Boolean seated "Attach the character at its seat origin";
    Real hike(min=0,max=1) "Extension from sitting upright to hiking out";
  end AnimationState;
  annotation(Documentation(info="<html><p>A Walker receives an ENU velocity and samples the support surface. A Rider attaches to the Rendered component of a moving vehicle. Both publish the same metre-scale human link poses. The link origins are at segment centres. Their longitudinal axis is local up. The walking root is at the soles and the riding root is at the seat.</p></html>"));
end Pedestrian;
