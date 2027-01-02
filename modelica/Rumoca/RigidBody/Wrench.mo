within Rumoca.RigidBody;
record Wrench "External non-gravity wrench expressed in the body frame"
  Real bodyForce[3] "Force [N]";
  Real bodyTorque[3] "Torque [N*m]";
  annotation(Documentation(info="<html>
<p>Supply the net force in newtons and torque in newton metres, both resolved in body
axes. Do not add weight to the force when using
<a href=\"modelica://Rumoca.RigidBody.vectorField\">vectorField</a>. The mass and
gravity magnitude in <a href=\"modelica://Rumoca.RigidBody.Parameters\">Parameters</a>
already determine that contribution.</p>
</html>"));
end Wrench;
