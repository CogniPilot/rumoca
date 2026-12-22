within RumPakStd.Entities.Humanoid;
package Microduck "Microduck walking robot on the MultiBodyLie articulated-body library"
  annotation(Documentation(info = "<html>
    <h4>Microduck biped</h4>
<p><a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.Robot\">Robot</a> is the named
assembly: fifteen bodies from
<a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.Components\">Components</a> joined by
revolute servos whose reflected rotor inertia is the joint's
<code>armature</code>, with sensor, camera and range-sensor mounts. Ground
contact is <a href=\"modelica://Rumoca.MultiBodyLie.Contact\">Rumoca.MultiBodyLie.Contact</a>:
four sole spheres per foot and one sphere per body, against the plane z = 0
with gravity along -z.</p>
<p><a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.Stand\">Stand</a> raises the leg
servo gains for standing; <a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.JawLocked\">JawLocked</a>
replaces the jaw servo with a rigid joint and folds the jaw inertia into the
head. <a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.PolicyInterface\">PolicyInterface</a>
maps walking-policy observations and actions to servo commands.
<a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.Mechanics\">Mechanics</a> holds the
articulation helpers used to place the robot on the ground at start.</p>
<p><a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.ArticulatedPlant\">ArticulatedPlant</a>
advances the 15-hinge robot every 5 ms. A scene supplies gravity, applied loads and
surface contacts for the current state. A scene that batches multiple physics steps
can call <code>ArticulatedMechanics.motionSystem</code>, query contacts and loads
at the returned body poses, and call <code>ContactDynamics.advance</code> at each step.
<a href=\"modelica://RumPakStd.Entities.Humanoid.Microduck.ContinuousArticulatedPlant\">ContinuousArticulatedPlant</a>
exposes the reduced-coordinate position and velocity equations for a solver selected by the host.</p>
<p>Perception converts sixty-four beam intersections into simulated head ToF ranges and classifies
short microphone level events. Singalong estimates major and minor keys from a semitone spectrum
and voices a diatonic triad for four robots. MicrophoneTick, RangeTick and SingalongTick wrap
these same functions on fixed-rate clocks for eFMI Algorithm and Production Code export.</p>
    </html>"));
end Microduck;
