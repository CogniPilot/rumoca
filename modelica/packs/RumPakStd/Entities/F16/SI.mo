within RumPakStd.Entities.F16;
model SI "F-16 flight plant in SI units"
  extends F16Euler;
  annotation(Documentation(info="<html>
<p>Uses metres, kilograms, seconds, newtons, and radians. Integration is
performed in SI coordinates. The shared airframe parameterization converts the
reference geometry, weight, inertia, and propulsion data before evaluating
the force and moment equations.</p>
</html>"));
end SI;
