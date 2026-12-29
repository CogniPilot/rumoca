// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Systems;
model ProbeContacts "Compliant world contact for independently moving sphere centres"
  extends SurfaceProbes;
  parameter Real damping[nProbes](each unit="N.s/m");
  input Real velocity[nProbes,3] "World velocities";
  output Real force[nProbes,3]=response[:,1:3];
  output Real normalLoad[nProbes]=response[:,4];
protected
  Real response[nProbes,5];
  function loads "Evaluate the complete skin response at each probe"
    input Real contacts[:,7],motion[:,3],support[:,3],coefficients[:];
    output Real result[size(contacts,1),5];
  algorithm
    for i in 1:size(contacts,1) loop
      result[i,:]:=Rumoca.Collision.skinForce(contacts[i,1],contacts[i,2:4],
        motion[i,:]-support[i,:],coefficients[i]);
    end for;
  end loads;
equation
  response=loads(witnesses,velocity,supportVelocity,damping);
  annotation(Documentation(info="<html>
<h4>Computing probe loads</h4>
<p>This system extends <a href=\"modelica://Rumoca.Simulation.Systems.SurfaceProbes\">SurfaceProbes</a> with a contact response. Supply each probe’s world velocity and a damping coefficient in newton seconds per metre.</p>
<p>For each probe, <code>force</code> gives the three components of the contact force and <code>normalLoad</code> gives the load along the contact normal. The response accounts for the velocity of the supporting surface.</p>
</html>"));
end ProbeContacts;
