// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function geometry "Static face area vectors, face locations, volumes and cell centres from oriented face triangles"
  input Integer cells, owner[:], neighbour[size(owner,1)], first[size(owner,1)+1], corners[:];
  input Real points[:,3];
  output Real area[size(owner,1),3]=zeros(size(owner,1),3),faceCentre[size(owner,1),3]=zeros(size(owner,1),3),volume[cells]=zeros(cells);
  output Real cellCentre[cells,3]=zeros(cells,3);
protected
  Real anchor[3],a[3],b[3],s[3],moment[3],v,ref[3],w,sumW;
  Integer f=1,j,next,o,n;
algorithm
  // A common nearby origin reduces cancellation when coordinates are georeferenced.
  assert(cells>0 and size(points,1)>=4 and first[1]==1 and first[size(owner,1)+1]==size(corners,1)+1,
    "Invalid mesh dimensions or polygon offsets");
  ref:=points[1,:];
  while f<=size(owner,1) loop
    o:=owner[f]; n:=neighbour[f];
    assert(o>=1 and o<=cells and n>=0 and n<=cells and o<>n and first[f+1]-first[f]>=3,
      "Invalid face ownership or polygon");
    anchor:=zeros(3);
    j:=first[f];
    while j<first[f+1] loop
      anchor:=anchor+(points[corners[j],:]-ref); j:=j+1;
    end while;
    anchor:=anchor/(first[f+1]-first[f]);
    area[f,:]:=zeros(3); faceCentre[f,:]:=zeros(3); sumW:=0;
    j:=first[f];
    while j<first[f+1] loop
      next:=if j+1<first[f+1] then j+1 else first[f];
      a:=points[corners[j],:]-ref; b:=points[corners[next],:]-ref;
      s:=0.5*cross(a-anchor,b-anchor); area[f,:]:=area[f,:]+s;
      w:=sqrt(s*s); sumW:=sumW+w;
      faceCentre[f,:]:=faceCentre[f,:]+(w/3)*(anchor+a+b);
      v:=(anchor*s)/3; moment:=(v/4)*(anchor+a+b);
      volume[o]:=volume[o]+v; cellCentre[o,:]:=cellCentre[o,:]+moment;
      if n>0 then
        volume[n]:=volume[n]-v; cellCentre[n,:]:=cellCentre[n,:]-moment;
      end if;
      j:=j+1;
    end while;
    assert(sumW>0,"Degenerate face");faceCentre[f,:]:=ref+faceCentre[f,:]/sumW;
    f:=f+1;
  end while;
  for c in 1:cells loop
    assert(volume[c]>0,"Nonpositive fluid volume");cellCentre[c,:]:=ref+cellCentre[c,:]/volume[c];
  end for;
end geometry;
