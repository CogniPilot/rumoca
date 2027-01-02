// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package DeckMotion "Landing surfaces reconstructed from time-stamped vessel reports"
  partial model Span "ENU origins and the shortest change of each deck angle"
    input Real east0, north0, up0, yaw0, roll0, pitch0;
    input Real east1, north1, up1, yaw1, roll1, pitch1;
  protected
    Real dx, dy, dz, dYaw, dRoll, dPitch;
  equation
    dx = east1 - east0;
    dy = north1 - north0;
    dz = up1 - up0;
    dYaw = atan2(sin(yaw1-yaw0),cos(yaw1-yaw0));
    dRoll = atan2(sin(roll1-roll0),cos(roll1-roll0));
    dPitch = atan2(sin(pitch1-pitch0),cos(pitch1-pitch0));
  end Span;

  model Pose "Deck pose at the displayed instant, with positive bow-up pitch"
    extends Span;
    input Real fraction;
    output Real east, north, up, yaw, roll, pitch;
  equation
    east = east0 + fraction*dx;
    north = north0 + fraction*dy;
    up = up0 + fraction*dz;
    yaw = yaw0 + fraction*dYaw;
    roll = roll0 + fraction*dRoll;
    pitch = pitch0 + fraction*dPitch;
  end Pose;

  model PlanarRates "Horizontal velocity and yaw rate published by the sailing plant"
    input Real ve0, vn0, yawRate0, ve1, vn1, yawRate1, fraction;
    output Real ve, vn, yawRate;
  equation
    ve = ve0 + fraction*(ve1-ve0);
    vn = vn0 + fraction*(vn1-vn0);
    yawRate = yawRate0 + fraction*(yawRate1-yawRate0);
  end PlanarRates;

  model Twist "Linear and angular velocity in ENU at the presented deck orientation"
    extends Span;
    input Real interval(unit="s"), yaw(unit="rad"), pitch(unit="rad");
    input Real measured "Positive for a vessel reporting its own planar rates";
    input Real measuredEast, measuredNorth, measuredYaw;
    output Real ve, vn, vu, we, wn, wu;
  protected
    Real duration, invTime, translation, rotation, inPlane, pitchRate, yawRate;
  equation
    // Reject sparse or duplicate reports. A reset in one channel does not
    // invalidate the other, and published planar rates remain authoritative.
    duration = noEvent(if interval > 0.005 and interval < 0.65 then interval else 0);
    invTime = noEvent(if duration > 0 then 1/max(0.005,duration) else 0);
    translation = noEvent(if sqrt(dx*dx + dy*dy + dz*dz) > 35*duration then 0 else invTime);
    rotation = noEvent(if sqrt(dRoll*dRoll + dPitch*dPitch + dYaw*dYaw) > 15*duration then 0 else invTime);
    ve = noEvent(if measured > 0 then measuredEast else translation*dx);
    vn = noEvent(if measured > 0 then measuredNorth else translation*dy);
    vu = translation*dz;
    // The pitch rotation in ZYX is the negative of the bow-up angle.
    inPlane = cos(pitch)*dRoll*rotation;
    pitchRate = -dPitch*rotation;
    yawRate = noEvent(if measured > 0 then measuredYaw else dYaw*rotation);
    we = cos(yaw)*inPlane - sin(yaw)*pitchRate;
    wn = sin(yaw)*inPlane + cos(yaw)*pitchRate;
    wu = yawRate + sin(pitch)*dRoll*rotation;
  end Twist;
  annotation(Documentation(info="<html>
<p>Use two reports with origins in east, north and up axes and angles in radians. Each angular
difference follows the shortest arc independently, so a yaw change from 179 to −179 degrees
interpolates through 180 degrees.</p>
</html>"));
end DeckMotion;
