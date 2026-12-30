// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
package ReplayRig "Spatial audio observations from the carry recording layout"
  model Tracks "Clip name, file, playback mode and bus. Link slots in the recording are zero based"
    constant String clips[9,4]={{"left","left-step.mp3","once","spatial"},
      {"right","right-step.mp3","once","spatial"},{"kick","kick.mp3","once","spatial"},
      {"drag","drag.mp3","loop","spatial"},{"lift","lift.mp3","once","spatial"},
      {"land","land.mp3","once","spatial"},{"servo","servo.wav","loop","spatial"},
      {"greeting","a3-kokoro-fenrir.mp3","once","priority"},{"whistle","a3-whistle.mp3","once","priority"}};
    constant Integer carton=30, shoulder=15, elbow=19, leftFoot=6, rightFoot=12;
    constant Real referenceDistance=6, maxDistance=900, initialGain=.7;
  end Tracks;

  model Support "Conservative sole support in the ankle-roll frame and support of the tracked payload"
    input Real agibot, carton, xUp, yUp, zUp, elevation;
    output Real gap;
  protected
    Real heel, toe, width, drop, radius, soleGap, boxGap;
  equation
    heel=noEvent(if agibot>0 then -.084 else -.054);
    toe=noEvent(if agibot>0 then .145 else .132);
    width=noEvent(if agibot>0 then .051 else .026);
    drop=noEvent(if agibot>0 then .057 else .025);
    radius=noEvent(if agibot>0 then .015 else .01);
    soleGap=elevation+min(heel*xUp,toe*xUp)-abs(yUp)*width-zUp*drop-radius;
    boxGap=elevation-abs(xUp)*.16887-abs(yUp)*.16228-abs(zUp)*.18169;
    gap=noEvent(if carton>0 then boxGap else soleGap);
  end Support;

  model Listen "Follow the centre of the orbit and two neighbours in larger fleets"
    input Real count, fullCarry, agibot, speaking;
    output Real center, west, north, perform, gain, fade;
  protected
    Real cols, row, lanes;
  equation
    cols=max(1,noEvent(-floor(-sqrt(count))));
    row=noEvent(floor(-floor(-count/cols)/2));
    center=min(count-1,row*cols+noEvent(floor(cols/2)));
    west=noEvent(if count<4 then -1 else center-1);
    north=noEvent(if count<4 then -1 else center-cols);
    lanes=noEvent(if count<4 then 1 else 3);
    perform=noEvent(if count<=1 then fullCarry*agibot else 0);
    gain=.83/sqrt(lanes)*noEvent(if speaking>0 then .32 else 1);
    fade=noEvent(if speaking>0 then .035 else .16);
  end Listen;
end ReplayRig;
