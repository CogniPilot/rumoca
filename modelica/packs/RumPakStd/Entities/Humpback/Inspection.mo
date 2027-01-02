// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
package Inspection "Inertia and contact geometry for the articulated animal"
  model Settings
    extends MassProperties;
  end Settings;

  model TailFrame "Join the two centers of mass at their common hinge"
    input Real bodyPitch(unit="rad"),tailPitch(unit="rad"),heading(unit="rad"),bank(unit="rad");
    input Real bodyArm(unit="m"),tailArm(unit="m");
    output Real east(unit="m"),north(unit="m"),up(unit="m");
    output Real roll(unit="rad"),pitch(unit="rad"),yaw(unit="rad");
  protected
    Real horizontal(unit="m");
  equation
    horizontal=bodyArm*cos(bodyPitch)-tailArm*cos(tailPitch);
    east=horizontal*cos(heading);
    north=horizontal*sin(heading);
    up=bodyArm*sin(bodyPitch)-tailArm*sin(tailPitch);
    roll=bank;
    pitch=-tailPitch;
    yaw=heading;
  end TailFrame;
  annotation(Documentation(info="<html>
<p><code>TailFrame</code> takes pitch, heading and bank in radians and lever arms in metres.
It places the tail centre relative to the body centre by joining the two arms at their shared
hinge.</p>
</html>"));
end Inspection;
