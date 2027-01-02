within Rumoca.RigidBody;
package Flight "Parameterized flight dynamics for fixed-wing and multirotor systems"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.RigidBody.Flight.FixedWingPlant\">FixedWingPlant</a> to
see a body with aerodynamic loads. Its default mass is 0.065 kg. The partial
<a href=\"modelica://Rumoca.RigidBody.Flight.FixedWingAerodynamics\">FixedWingAerodynamics</a>
expresses the loads in forward, left and up body axes. Check the frame convention when
supplying data from another model.</p>
</html>"));
end Flight;
