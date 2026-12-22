within RumPakStd.Entities.Hobie16;
model Grounded "Hobie 16 on dry ground with sailing dynamics inactive"
  extends RumPakStd.Systems.GroundPlacement(
    mass=205, ixx=187, iyy=292, izz=315,
    support=[-1.4,-1.02,-0.37; 1.4,-1.02,-0.37; -1.4,1.02,-0.37; 1.4,1.02,-0.37]);
initial equation
  assert(false, "Hobie 16 is placed on dry ground. Sailing dynamics are inactive.", AssertionLevel.warning);
  annotation(Documentation(info="<html><p>Uses rigid-body gravity and hull
    contact. Choose <a href=\"modelica://RumPakStd.Entities.Hobie16.System\">System</a>
    for the water-coupled sailing model.</p></html>"));
end Grounded;
