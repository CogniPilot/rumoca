// SPDX-License-Identifier: Apache-2.0
within Rumoca.Meshing;
function refineFluidGaps "Raise refinement levels in resolved fluid passages between two solid walls"
  input Integer labels[:,:,:] "Negative for solid, zero for fluid";
  input Integer requested[size(labels,1),size(labels,2),size(labels,3)];
  input Integer levels(min=0);
  input Integer cellsAcross(min=0) "Minimum desired cells across an axis-aligned gap";
  output Integer refined[size(labels,1),size(labels,2),size(labels,3)];
protected
  Integer n[3]=size(labels),p[3]={1,1,1},across,up,start,gap,level,i,j,k,g;
algorithm
  refined:=requested;
  if cellsAcross<2 or levels==0 then return;end if;
  for axis in 1:3 loop
    across:=mod(axis,3)+1;
    up:=mod(axis+1,3)+1;
    j:=1;
    while j<=n[across] loop
      k:=1;
      while k<=n[up] loop
        p[across]:=j;
        p[up]:=k;
        start:=0;
        i:=1;
        while i<=n[axis] loop
          p[axis]:=i;
          if labels[p[1],p[2],p[3]]<0 then
            if start>0 and start<i then
              gap:=i-start;
              level:=0;
              while level<levels and cellsAcross*integer(2^(levels-level))>gap loop
                level:=level+1;
              end while;
              g:=start;
              while g<i loop
                p[axis]:=g;
                refined[p[1],p[2],p[3]]:=max(level,refined[p[1],p[2],p[3]]);
                g:=g+1;
              end while;
            end if;
            start:=i+1;
          end if;
          i:=i+1;
        end while;
        k:=k+1;
      end while;
      j:=j+1;
    end while;
  end for;
  annotation(Documentation(info="<html><p>Scans the finest classification along each grid axis and counts the fluid intervals between solid runs. Gaps open to the domain boundary receive only the normal surface refinement. The finest background spacing bounds the achievable resolution. For inclined walls the measured axial width can exceed the true normal width. Inspect the achieved passage cross-section before using the mesh.</p></html>"));
end refineFluidGaps;
