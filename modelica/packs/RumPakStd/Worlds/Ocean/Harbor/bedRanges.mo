// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
function bedRanges "Acoustic and optical returns from the same beach and reef as the hulls"
  extends Rumoca.Simulation.Robotics.Fields.RaySamples;
  import Shore=Rumoca.Marine.Sailing.Shore;
protected
  Boolean candidates[46];
  Real height,point[3],surface[4],along;
algorithm
  hit:=fill(limit+1,size(directions,1));
  (candidates,height):=Shore.rockCandidates(origin,limit);
  for i in 1:size(directions,1) loop
    along:=0;
    for step in 1:72 loop
      point:=origin+along*directions[i,:];
      surface:=Shore.skinSurface(point,candidates);
      if surface[4]<.015 then
        hit[i]:=along;
        break;
      end if;
      // Limit steps on steep beaches and through narrow reef outcrops.
      along:=along+min(.65,max(.015,.66*surface[4]));
      if along>limit then break;end if;
    end for;
  end for;
  annotation(Inline=false);
end bedRanges;
