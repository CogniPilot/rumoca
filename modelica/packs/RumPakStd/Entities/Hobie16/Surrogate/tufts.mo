within RumPakStd.Entities.Hobie16.Surrogate;
function tufts "Advance the existing ribbon model along the predicted sail panels"
  import Sail=Rumoca.Marine.Sailing.SailMembrane;
  input Real last[8,2,3,3],points[192],axes[2,3,3],gravity[3],apparent[3],spin[3],clock;
  output Real ribbons[8,2,3,3];
protected
  Real local[64,3],air[2,6,3],site[12,6],g[2,3];
algorithm
  for i in 1:64 loop
    local[i,:]:=points[3*i-2:3*i];
  end for;
  for i in 1:2 loop
    g[i,:]:=transpose(axes[i,:,:])*gravity;
  end for;
  (air[1,:,:],,,site[1:6,:]):=Sail.sailTelltales(local[1:40,:],zeros(40,3),
    transpose(axes[1,:,:])*apparent,transpose(axes[1,:,:])*spin,clock,2,{3,5,5},false,zeros(27,3));
  (air[2,:,:],,,site[7:12,:]):=Sail.sailTelltales(local[41:64,:],zeros(24,3),
    transpose(axes[2,:,:])*apparent,transpose(axes[2,:,:])*spin,clock,2,{2,4,5},false,zeros(15,3));
  ribbons:=Rig.moveTapes(last,site,g,air,clock,dt);
end tufts;
