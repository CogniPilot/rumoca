within RumPakStd.Entities.Pedestrian.Momentum;
function jointAngles "Local pitch and roll offsets from the MHR A-pose, in its Y-up frame"
  input Real phase(unit="rad"), walk(min=0,max=1), sit(min=0,max=1), hike(min=0,max=1);
  output Real angles[14,2] "Root, spine, then left and right hip, knee, ankle, shoulder, elbow, wrist";
protected
  Real side, swing, fold;
  Integer row;
algorithm
  angles:=zeros(14,2);
  angles[1,2]:=.035*walk*sin(phase);
  angles[2,1]:=.045*walk-.58*sit*hike;
  for leg in 1:2 loop
    side:=if leg==1 then 1 else -1;
    row:=3+6*(leg-1);
    swing:=side*sin(phase);
    fold:=max(0,-side*cos(phase));
    angles[row,:]:={-.48*walk*swing-1.42*sit,-side*.10};
    angles[row+1,1]:=.85*walk*fold^2+sit*(1.43-.93*hike);
    angles[row+2,1]:=-.22*walk*fold-.06*sit;
    // The bind forearm points both outward and forward. Lower the whole chain
    // so the wrist hangs below the elbow, then swing opposite the advancing hip.
    angles[row+3,:]:={.20+.29*walk*swing-.52*sit,
      -side*(.62+.075*walk*max(0,-swing)-.02*sit)};
    angles[row+4,:]:={.19-.17*walk*max(0,-swing)-1.27*sit,-side*.22*(1-sit)};
    angles[row+5,:]:={.29-.21*sit,side*.126*(1-sit)};
  end for;
end jointAngles;
