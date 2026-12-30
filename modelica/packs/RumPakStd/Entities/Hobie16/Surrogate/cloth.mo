within RumPakStd.Entities.Hobie16.Surrogate;
function cloth "Return both deformed membranes in hull axes, preserving tack locations"
  input Real local[192],axes[2,3,3];
  output Real points[64,3];
protected
  Real main[40,3],jib[24,3];
algorithm
  for i in 1:40 loop
    main[i,:]:=local[3*i-2:3*i];
  end for;
  for i in 1:24 loop
    jib[i,:]:=local[118+3*i:120+3*i];
  end for;
  points:=Rumoca.Marine.Sailing.RigContact.sailVertices(main,jib,axes,Rig.pivot);
end cloth;
