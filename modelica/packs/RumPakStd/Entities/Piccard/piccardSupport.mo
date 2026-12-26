within RumPakStd.Entities.Piccard;
function piccardSupport "Point on a Piccard cylinder or plate furthest along the supplied body-frame normal"
  input Real solid[7],direction[3];
  output Real witness[3];
protected
  Integer axis;
  Real offset[3],length,radius;
algorithm
  axis:=integer(solid[7]);
  if axis==0 then
    for i in 1:3 loop
      offset[i]:=if abs(direction[i])>1e-7 then sign(direction[i])*solid[3+i] else 0;
    end for;
  else
    offset:=direction;offset[axis]:=0;
    length:=sqrt(offset*offset);
    radius:=if axis==1 then solid[5] else solid[4];
    offset:=if length>1e-7 then (radius/length)*offset else zeros(3);
    offset[axis]:=if abs(direction[axis])>1e-7 then sign(direction[axis])*solid[3+axis] else 0;
  end if;
  witness:=solid[1:3]+offset;
end piccardSupport;
