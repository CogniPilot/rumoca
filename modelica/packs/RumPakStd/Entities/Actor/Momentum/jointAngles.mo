within RumPakStd.Entities.Actor.Momentum;
function jointAngles "Local pitch and roll offsets from the MHR A-pose, in its Y-up frame"
  input Real phase(unit="rad"), walk(min=0,max=1), sit(min=0,max=1), hike(min=0,max=1);
  output Real angles[14,2] "Root, spine, then left and right hip, knee, ankle, shoulder, elbow, wrist";
algorithm
  for channel in 1:14 loop
    for axis in 1:2 loop
      angles[channel,axis]:=Rumoca.Rendering.StreetView.angle(
        if channel<9 then channel else channel-6,if channel<9 then 1 else -1,
        phase,walk,sit,hike,axis);
    end for;
  end for;
end jointAngles;
