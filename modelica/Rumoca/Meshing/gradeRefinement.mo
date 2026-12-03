// SPDX-License-Identifier: Apache-2.0
within Rumoca.Meshing;
function gradeRefinement "Reserve intermediate cell widths around each finer fluid region"
  input Integer labels[:,:,:] "Negative for solid, zero for fluid";
  input Integer requested[size(labels,1),size(labels,2),size(labels,3)];
  input Integer levels(min=0),gradingCells(min=0) "Coarser cell widths between successive splits";
  output Integer graded[size(labels,1),size(labels,2),size(labels,3)];
protected
  Integer n[3]=size(labels),width,parent,pad,lo[3],hi[3],i,j,k,x,y,z;
  Boolean fluid,split;
algorithm
  graded:=requested;
  if gradingCells==0 or levels<2 then return;end if;
  for d in 1:3 loop
    assert(mod(n[d],integer(2^levels))==0,"Expected grid dimensions aligned to the coarsest cells");
  end for;
  // Fine to coarse so the next pass also grades the buffer created by this one.
  for level in levels:-1:2 loop
    width:=integer(2^(levels-level+1));
    parent:=2*width;
    pad:=gradingCells*width;
    k:=1;
    while k<=n[3] loop
      j:=1;
      while j<=n[2] loop
        i:=1;
        while i<=n[1] loop
          fluid:=false;
          split:=false;
          z:=k;
          while z<=k+width-1 loop
            y:=j;
            while y<=j+width-1 loop
              x:=i;
              while x<=i+width-1 loop
                fluid:=fluid or labels[x,y,z]>=0;
                split:=split or labels[x,y,z]<0 or graded[x,y,z]>=level;
                x:=x+1;
              end while;
              y:=y+1;
            end while;
            z:=z+1;
          end while;
          if fluid and split then
            lo:={i,j,k};
            for d in 1:3 loop
              hi[d]:=min(n[d],lo[d]+width-1+pad);
              lo[d]:=1+parent*div(max(0,lo[d]-1-pad),parent);
            end for;
            // One tag forces the aligned parent to split during leaf selection.
            z:=lo[3];
            while z<=hi[3] loop
              y:=lo[2];
              while y<=hi[2] loop
                x:=lo[1];
                while x<=hi[1] loop
                  graded[x,y,z]:=max(graded[x,y,z],level-1);
                  x:=x+parent;
                end while;
                y:=y+parent;
              end while;
              z:=z+parent;
            end while;
          end if;
          i:=i+width;
        end while;
        j:=j+width;
      end while;
      k:=k+width;
    end while;
  end for;
end gradeRefinement;
