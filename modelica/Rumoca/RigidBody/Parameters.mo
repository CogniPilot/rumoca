within Rumoca.RigidBody;
record Parameters "Physical parameters used by the pure rigid-body vector field"
  Real mass(min=0.0) "Mass [kg]; callers must require mass > 0";
  Real gravity(min=0.0) "Gravity magnitude [m/s^2]";
  Real inertia[3, 3] "Body inertia [kg*m^2]";
  Real quaternionNormGain(min=0.0)
    "Off-manifold norm stabilization; zero gives the physical vector field";
  annotation(Documentation(info="<html>
<p>Use positive mass in kilograms, nonnegative gravity magnitude in m/s² and a symmetric
positive-definite body inertia in kg·m². A zero quaternion norm gain removes the
stabilization term. Start with a unit quaternion in either case.</p>
</html>"));
end Parameters;
