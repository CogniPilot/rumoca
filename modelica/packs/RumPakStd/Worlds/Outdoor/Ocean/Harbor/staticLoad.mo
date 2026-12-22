within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
function staticLoad "Integrate compressive contact loads over a shell in ENU"
  import Shore = Rumoca.Marine.Sailing.Shore;
  input Real position[3],rotation[3,3],velocity[3],spin[3],sites[:,4],boxes[:,7],radius;
  output Real wrench[6];
protected
  Real arm[3],point[3],contact[5],upper;
  Real extent[3],lo[3],hi[3],c,s;
  Boolean candidates[46],nearBox;
algorithm
  wrench:=zeros(6);
  nearBox:=false;
  // Bound the nearby dock pieces once per pose. A shell in open water
  // beside the crosshead should not need terrain queries at every site.
  lo:=position+fill(radius,3);
  hi:=position-fill(radius,3);
  for i in 1:size(boxes,1) loop
    c:=abs(cos(boxes[i,7]));
    s:=abs(sin(boxes[i,7]));
    extent:={c*boxes[i,4]+s*boxes[i,5],s*boxes[i,4]+c*boxes[i,5],boxes[i,6]};
    if max(abs(position-boxes[i,1:3])-extent)<=radius then
      nearBox:=true;
      for j in 1:3 loop
        lo[j]:=min(lo[j],boxes[i,j]-extent[j]);
        hi[j]:=max(hi[j],boxes[i,j]+extent[j]);
      end for;
    end if;
  end for;
  if not nearBox and Shore.clearOfShore(position[1],position[2],position[3]-radius,radius) then return; end if;
  (candidates,upper):=Shore.rockCandidates(position,radius);
  upper:=max(upper,Shore.sandHeightUpperBound(position[1],position[2],radius));
  for k in 1:size(sites,1) loop
    arm:=rotation*sites[k,1:3];
    point:=position+arm;
    if point[3]<=upper or (nearBox and min(point-lo)>=0 and min(hi-point)>=0) then
      contact:=Shore.skinContact(point,1,0,velocity+cross(spin,arm),sites[k,4],0,candidates,boxes);
      wrench[1:3]:=wrench[1:3]+contact[1:3];
      wrench[4:6]:=wrench[4:6]+cross(arm,contact[1:3]);
    end if;
  end for;
end staticLoad;
