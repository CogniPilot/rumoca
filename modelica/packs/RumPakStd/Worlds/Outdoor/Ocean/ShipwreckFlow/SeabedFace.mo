within RumPakStd.Worlds.Outdoor.Ocean.ShipwreckFlow;
model SeabedFace "Clip a fitted polygon to the water above a planar seabed in survey ENU"
  function clip
    input Real vertices[16,3], count, bed;
    output Real wet[32,4] "Ordered wet polygon. Column 1 identifies an input vertex (+) or a crossed edge (-). Zero ends the loop.";
  protected
    Integer k, next;
    Real t;
  algorithm
    wet:=zeros(32,4);
    k:=0;
    for j in 1:16 loop
      if j<=count then
        next:=if j==count then 1 else j+1;
        if vertices[j,3]>=bed then
          k:=k+1;
          wet[k,1]:=j;
          wet[k,2:4]:=vertices[j,:];
        end if;
        if (vertices[j,3]-bed)*(vertices[next,3]-bed)<0 then
          t:=(bed-vertices[j,3])/(vertices[next,3]-vertices[j,3]);
          k:=k+1;
          wet[k,1]:=-j;
          for d in 1:2 loop
            wet[k,d+1]:=vertices[j,d]+t*(vertices[next,d]-vertices[j,d]);
          end for;
          wet[k,4]:=bed;
        end if;
      end if;
    end for;
  end clip;
  input Real vertices[16,3], count, bed;
  output Real polygon[32,4]=clip(vertices,count,bed);
end SeabedFace;
