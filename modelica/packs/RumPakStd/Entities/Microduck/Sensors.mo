within RumPakStd.Entities.Microduck;
package Sensors "Inertial processing; head range and microphone processing are in Perception"
  function specificForce "Accelerometer at an offset: acceleration minus gravity"
    input Real worldToBody[3,3];
    input Real originAcceleration[3](each unit = "m/s2") "World coordinates";
    input Real angularVelocity[3](each unit = "rad/s") "Body coordinates";
    input Real angularAcceleration[3](each unit = "rad/s2") "Body coordinates";
    input Real offset[3](each unit = "m") "Body coordinates";
    input Real gravity[3](each unit = "m/s2") = {0,0,-9.80665};
    output Real value[3](each unit = "m/s2");
  algorithm
    value := worldToBody*(originAcceleration-gravity)
      +cross(angularAcceleration,offset)+cross(angularVelocity,cross(angularVelocity,offset));
    annotation(Documentation(info="<html>
<p>For aligned axes at rest with default gravity the result is <code>{0,0,9.80665}</code>
m/s². In free fall with zero rotation and origin acceleration equal to gravity, all three
components vanish.</p>
</html>"));
  end specificForce;
  annotation(Documentation(info="<html>
<p>Evaluate
<a href=\"modelica://RumPakStd.Entities.Microduck.Sensors.specificForce\">specificForce</a>
with the origin acceleration in world axes and the sensor offset in body axes. The offset
matters during rotation even if the origin is stationary.</p>
</html>"));
end Sensors;
