within Rumoca.Systems;
package Actors "Kinematic people for populated scenes"
  extends Modelica.Icons.Package;
  constant Integer linkCount=10 "Torso, head, left thigh, shin, upper arm, forearm, then the right limbs";
  annotation(Documentation(info="<html><p>A Walker receives an ENU velocity and samples the support surface. A Rider attaches to the Rendered component of a moving vehicle. Both publish the same metre-scale human link poses. The link origins are at segment centres. Their longitudinal axis is local up. The walking root is at the soles and the riding root is at the seat.</p></html>"));
end Actors;
