within RumPakStd.Entities.Microduck;
package SkateWheels "Passive Pollen inline skate wheels for the island MicroDuck"
  model Wheel "RollerSkates.PassiveWheel on sloped terrain with bearing loss and a packed self-contact wrench"
    extends RollerSkates.PassiveWheel(
      bearingDamping=1.0e-4 "Estimated bearing loss, about one second of unloaded spin-down per e-fold",
      additionalForce=selfWrench[1:3],
      additionalMoment=selfWrench[4:6]);
    input Real selfWrench[6]=zeros(6) "Self-contact force then moment about the axle, world axes";
    output Real pose[12] "World position and row-major rotation matrix";
    output Real normal(unit="N") "Ground normal load";
  equation
    pose=cat(1,centre,toWorld[1,:],toWorld[2,:],toWorld[3,:]);
    normal=normalForce;
  end Wheel;
  annotation(Documentation(info="<html>
<p>The wheel reports ground normal load in newtons. Supply any internal contact load as world
force and moment about the axle. The twelve pose entries hold position followed by the
rotation matrix in row order.</p>
</html>"));
end SkateWheels;
