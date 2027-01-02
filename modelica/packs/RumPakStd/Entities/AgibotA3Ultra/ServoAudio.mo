// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
package ServoAudio "Relative joint motion driving four limb emitters"
  model Rig "Link names in parent-to-child order. Each emitter follows the indicated link"
    constant String channel="servo";
    constant String emitters[4]={"left_ankle_pitch_Link","left_shoulder_yaw_Link",
      "right_ankle_pitch_Link","right_shoulder_yaw_Link"};
    constant String chains[4,5]={
      {"left_hip_roll_Link","left_hip_yaw_Link","left_knee_Link","left_ankle_pitch_Link","left_ankle_roll_Link"},
      {"left_shoulder_pitch_Link","left_shoulder_roll_Link","left_shoulder_yaw_Link","left_elbow_Link",""},
      {"right_hip_roll_Link","right_hip_yaw_Link","right_knee_Link","right_ankle_pitch_Link","right_ankle_roll_Link"},
      {"right_shoulder_pitch_Link","right_shoulder_roll_Link","right_shoulder_yaw_Link","right_elbow_Link",""}};
  end Rig;

  model ServoTick "Ignore duplicates and prime the estimator after a reset or a long frame"
    input Real clockSeconds, priorSeconds, first, reset;
    output Real samplePose, interval;
  protected
    Real dt;
  equation
    dt=clockSeconds-priorSeconds;
    samplePose=noEvent(if first>0 or reset>0 or abs(dt)>0 then 1 else 0);
    interval=noEvent(if reset<=0 and first<=0 and dt>0 and dt<.15 then dt else 0);
  end ServoTick;

  model ServoJoint "Conjugate the parent's orientation to reject whole-body rotation"
    input Real pw, px, py, pz, cw, cx, cy, cz;
    input Real oldW, oldX, oldY, oldZ, interval, fastest;
    output Real w, x, y, z, speed;
  protected
    Real cosine, velocity;
  equation
    w=pw*cw+px*cx+py*cy+pz*cz;
    x=pw*cx-px*cw-py*cz+pz*cy;
    y=pw*cy-py*cw-pz*cx+px*cz;
    z=pw*cz-pz*cw-px*cy+py*cx;
    cosine=min(1,abs(oldW*w+oldX*x+oldY*y+oldZ*z));
    velocity=2*acos(cosine)/max(interval,1e-12);
    speed=noEvent(if interval>0 then max(fastest,velocity) else 0);
  end ServoJoint;

  model ServoVoice "Pose hold expires on the audio clock, including when the solver pauses"
    input Real speed, nowMs, updatedMs;
    output Real volume, pitch, frequency;
  protected
    Real motion;
  equation
    motion=noEvent(if nowMs-updatedMs<350 then min(1,max(0,(speed-.22)/5)) else 0);
    volume=.25*motion^.65;
    pitch=.82+1.2*motion;
    frequency=1450+950*motion;
  end ServoVoice;
  annotation(Documentation(info="<html>
<p><code>ServoJoint</code> compares child and parent orientations to isolate relative joint
motion. A rigid rotation of the whole body should leave that speed unchanged. Use
<code>ServoTick</code> to handle repeated timestamps and resets.</p>
</html>"));
end ServoAudio;
