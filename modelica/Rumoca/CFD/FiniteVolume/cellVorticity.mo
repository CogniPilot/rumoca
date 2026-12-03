// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function cellVorticity "Curl from an inverse-distance weighted linear fit to face-connected fluid neighbours"
  input Real positions[:,3] "First row is the cell centre; identical points carry zero weight";
  input Real velocities[size(positions,1),3];
  output Real curl[3](each unit="1/s");
  output Boolean valid;
protected
  Real normal[3,3]=zeros(3,3),rhs[3,3]=zeros(3,3),gradient[3,3];
  Real d[3],du[3],length2,determinant,scale,cofactor[3,3];
  Integer n=2;
algorithm
  while n<=size(positions,1) loop
    d:=positions[n,:]-positions[1,:]; du:=velocities[n,:]-velocities[1,:];
    length2:=d*d;
    if length2>0 then
      for j in 1:3 loop
        normal[j,:]:=normal[j,:]+(d[j]/length2)*d;
        rhs[j,:]:=rhs[j,:]+(d[j]/length2)*du;
      end for;
    end if;
    n:=n+1;
  end while;
  cofactor[1,:]:=cross(normal[2,:],normal[3,:]);
  cofactor[2,:]:=cross(normal[3,:],normal[1,:]);
  cofactor[3,:]:=cross(normal[1,:],normal[2,:]);
  determinant:=normal[1,:]*cofactor[1,:];
  scale:=(normal[1,1]+normal[2,2]+normal[3,3])/3;
  valid:=scale>0 and determinant>1e-3*scale^3;
  curl:=zeros(3);
  if valid then
    gradient:=(cofactor*rhs)/determinant;
    curl:={gradient[2,3]-gradient[3,2],gradient[3,1]-gradient[1,3],gradient[1,2]-gradient[2,1]};
  end if;
end cellVorticity;
