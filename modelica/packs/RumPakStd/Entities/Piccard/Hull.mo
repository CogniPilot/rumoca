within RumPakStd.Entities.Piccard;
model Hull "Pressure hull, viewport, frame and thruster ducts in the shared collision service"
  extends Rumoca.Simulation.Systems.ShellContacts(final sites=samples());

  function samples "Eight extremal points per component and six points on the spherical viewport"
    output Real points[8*PiccardSolids.count+6,4];
  protected
    Real direction[3];
  algorithm
    for i in 1:PiccardSolids.count loop
      for j in 1:8 loop
        direction:={if j<=4 then -1 else 1,if mod(j-1,4)<2 then -1 else 1,if mod(j,2)==1 then -1 else 1};
        points[8*(i-1)+j,:]:=cat(1,piccardSupport(PiccardSolids.primitives[i,:],direction),{16.0});
      end for;
    end for;
    for j in 1:6 loop
      direction:=zeros(3);
      direction[1+mod(j-1,3)]:=if j<=3 then 1 else -1;
      points[8*PiccardSolids.count+j,:]:=cat(1,PiccardSolids.dome[1:3]+PiccardSolids.dome[4]*direction,{32.0});
    end for;
  end samples;
end Hull;
