within Rumoca.Marine.Sensors;
function dvlHeightCorrection "Vertical residual from overlapping four-beam footprints on one locally planar surface"
  input Real observed[4,3],reference[4,3];
  output Real correction;
  output Boolean accepted;
protected
  Real normal[3],center[3],residual[4],heightError,minimum,maximum,distance;
  Integer count;
algorithm
  normal:=cross(reference[1,:]-reference[2,:],reference[3,:]-reference[4,:]);
  center:=(reference[1,:]+reference[2,:]+reference[3,:]+reference[4,:])/4;
  // Reject vertical or degenerate patches, and hits on opposite sides of a discontinuity.
  accepted:=normal[3]^2>.5*(normal*normal) and abs(normal[3])>1e-6;
  correction:=0;count:=0;minimum:=1e9;maximum:=-1e9;
  if accepted then
    for k in 1:4 loop
      residual[k]:=normal*(reference[k,:]-center)/normal[3];
      if abs(residual[k])>.045 then accepted:=false;end if;
    end for;
    for k in 1:4 loop
      distance:=min({(observed[k,1]-reference[j,1])^2+(observed[k,2]-reference[j,2])^2 for j in 1:4});
      if distance<.30^2 then
        heightError:=normal*(center-observed[k,:])/normal[3];
        correction:=correction+heightError;count:=count+1;
        minimum:=min(minimum,heightError);maximum:=max(maximum,heightError);
      end if;
    end for;
    correction:=correction/max(1,count);
    accepted:=accepted and count>=3 and maximum-minimum<.10 and abs(correction)<.20;
  end if;
end dvlHeightCorrection;
