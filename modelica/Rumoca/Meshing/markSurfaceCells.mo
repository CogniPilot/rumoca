within Rumoca.Meshing;
function markSurfaceCells "Capture under-resolved solid walls using triangle–cell intersections"
  input Integer labels[:,:,:];
  input Real triangles[:,3,3](each unit="m"),lower[3](each unit="m"),h[3](each unit="m");
  output Integer marked[size(labels,1),size(labels,2),size(labels,3)];
protected
  Integer normalAxis,step[3],minus[3],plus[3];
  Integer n[3]=size(labels),lo[3],hi[3];
  Real verts[3,3],bands[10,5],centre[3],value;
  Boolean overlap;
algorithm
  marked:=labels;
  for t in 1:size(triangles,1) loop
    for j in 1:3 loop verts[j,:]:=(triangles[t,j,:]-lower)./h;end for;
    for k in 1:3 loop
      lo[k]:=max(1,1+integer(floor(min(verts[:,k])+1e-9)));
      hi[k]:=min(n[k],integer(ceil(max(verts[:,k])-1e-9)));
    end for;
    // A strictly interior overlap excludes a triangle lying on a grid plane.
    // The ordinary solid-centre test already handles that aligned boundary.
    if min(hi-lo)>=0 then
      bands:=triangleBoxBands(verts,fill(0.5-1e-9,3));
      // In grid coordinates, the dominant normal identifies the two cell centres
      // across this wall. Keep resolved surfaces on the original classification.
      normalAxis:=1;
      for q in 2:3 loop
        if abs(bands[1,q])>abs(bands[1,normalAxis]) then normalAxis:=q;end if;
      end for;
      step:={0,0,0};step[normalAxis]:=1;
      for k in lo[3]:hi[3] loop
        for j in lo[2]:hi[2] loop
          for i in lo[1]:hi[1] loop
            if marked[i,j,k]>=0 then
              centre:={i-0.5,j-0.5,k-0.5};
              overlap:=true;
              for q in 1:10 loop
                value:=bands[q,1:3]*centre;
                if bands[q,4]<bands[q,5] and (value<=bands[q,4] or value>=bands[q,5]) then
                  overlap:=false;break;
                end if;
              end for;
              if overlap then
                minus:={max(1,i-step[1]),max(1,j-step[2]),max(1,k-step[3])};
                plus:={min(n[1],i+step[1]),min(n[2],j+step[2]),min(n[3],k+step[3])};
                if labels[minus[1],minus[2],minus[3]]>=0 and labels[plus[1],plus[2],plus[3]]>=0 then
                  marked[i,j,k]:=-1;
                end if;
              end if;
            end if;
          end for;
        end for;
      end for;
    end if;
  end for;
end markSurfaceCells;
