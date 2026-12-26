within RumPakStd.Entities.F16;
model English "F-16 flight plant in US customary units"
  extends PartialPlant(final useSI=false);
  annotation(Documentation(info="<html>
<p>Airspeed and translation use feet and seconds, loads use pounds-force and
pound-force feet, and control surfaces use degrees. Aircraft attitude and body
angular rates use radians and radians per second, as in the reference model.</p>
</html>"));
end English;
