within RumPakStd.Entities.Rdd2;
block LogLinearController "RDD2 parameterization of the log-linear controller"
  extends Rumoca.Control.Multirotor.LogLinear.Controller(
    mass = Airframe.mass,
    gravity = FlightControl.gravity,
    thrustTrim = FlightControl.trim,
    attitudeGain = FlightControl.attitudeGain,
    positionGain_s2 = FlightControl.positionGain,
    velocityGain_s = FlightControl.velocityGain);
  annotation(Documentation(info="<html>
    <p>Applies the RDD2 mass, design gravity, trim thrust, and attitude gains
    to <code>Rumoca.Control.Multirotor.LogLinear.Controller</code>. The reusable
    geometric control algorithms remain in the <code>Control</code> library.</p>
  </html>"));
end LogLinearController;
