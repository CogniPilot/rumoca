within RumPakStd.Entities.Hobie16;
model MastSkin "Bend the aluminium extrusion at every luff station in the displayed frame"
  input Real spine[13,3] "Step, ten luff-axis points, cap and mast forward direction in hull axes";
  output Real skin[560,3] "Vertex order of the Hobie mast in hobie-rigged.glb";
protected
  function sections
    input Real axis[13,3];
    output Real mesh[560,3];
  protected
    // Place a ring at every sewn joint. The straight faces between rings
    // then follow the entire edge of each panel, including under load.
    constant Integer rings[12]={0,2,5,8,11,14,17,20,23,27,31,32};
    // The upper cap has split vertices at the exported UV seams.
    constant Integer rim[22]={1,2,3,3,4,5,5,6,7,8,9,9,10,10,11,11,12,12,13,13,14,15};
    Real aft[3],side[3],profile[15,3],centre[3],angle,x,y,w;
    Integer lower,row,interval;
  algorithm
    mesh:=zeros(560,3);
    // The recurrent plant has no spar until its first geometry sample.
    if axis[12,3]<=axis[1,3] then return; end if;
    profile:=zeros(15,3);
    aft:=-axis[13,:];
    side:=cross({0,0,1},axis[13,:]);
    side:=side/max(1e-9,sqrt(side*side));
    for j in 1:15 loop
      angle:=(j-1)*6.283185307179586/14;
      x:=sin(angle);
      y:=-cos(angle);
      // The bolt rope is 42 mm aft of the pivot, just inside the track.
      profile[j,:]:=-(.009+.055*x)*aft+.039*y*(.80+.26*x)*side;
    end for;
    interval:=1;
    for ring in 0:32 loop
      if ring>rings[interval+1] then interval:=interval+1; end if;
      lower:=rings[interval];
      w:=(ring-lower)/(rings[interval+1]-lower);
      centre:=(1-w)*axis[interval,:]+w*axis[interval+1,:];
      row:=15*(32-ring);
      for j in 1:15 loop
        mesh[row+j,:]:=centre+profile[j,:];
      end for;
    end for;
    for j in 1:14 loop
      mesh[495+j,:]:=axis[12,:]-.009*aft;
      mesh[531+j,:]:=axis[1,:]-.009*aft;
    end for;
    for j in 1:22 loop
      mesh[509+j,:]:=mesh[rim[j],:];
    end for;
    mesh[546:560,:]:=mesh[481:495,:];
  end sections;
equation
  skin=sections(spine);
end MastSkin;
