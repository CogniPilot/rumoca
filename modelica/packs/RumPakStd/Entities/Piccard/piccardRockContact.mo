within RumPakStd.Entities.Piccard;
function piccardRockContact "Piccard's viewport and hardware against the baked shoreline boulder facets"
  input Real position[3],T[3,3],velocity[3],omega[3];
  output Real force[3],moment[3];
protected
  constant Real margin=.003;
  .Rumoca.Collision.Material material(k=7200,d=1.6,mu=.24,eps=.0003,v_eps=.10);
  .Rumoca.Collision.ContactPoint contact;
  Boolean candidates[46];
  Real highest,centre[3],delta[3],inverse[3,3],gradient[3],magnitude;
  Real faces[80,4],bodyToWorld[3,3],normal[3],witness[3],arm[3],bestArm[3],bestNormal[3],w[3],f[3];
  Real gap,planeGap,bestGap;
algorithm
  force:=zeros(3);moment:=zeros(3);
  (candidates,highest):=Rumoca.Marine.Sailing.Shore.rockCandidates(position,PiccardSolids.reach+margin);
  bodyToWorld:=transpose(T);w:=bodyToWorld*omega;
  for rock in 1:46 loop
    if candidates[rock] then
      centre:=Rumoca.Marine.Sailing.Shore.rocks[rock,1:3];
      inverse:=[Rumoca.Marine.Sailing.Shore.rocks[rock,5],Rumoca.Marine.Sailing.Shore.rocks[rock,6],Rumoca.Marine.Sailing.Shore.rocks[rock,7];
        Rumoca.Marine.Sailing.Shore.rocks[rock,8],Rumoca.Marine.Sailing.Shore.rocks[rock,9],Rumoca.Marine.Sailing.Shore.rocks[rock,10];
        Rumoca.Marine.Sailing.Shore.rocks[rock,11],Rumoca.Marine.Sailing.Shore.rocks[rock,12],Rumoca.Marine.Sailing.Shore.rocks[rock,13]];
      delta:=inverse*(position-centre);
      // Put the actual transformed rock planes in the Piccard frame once for
      // all 13 parts and the viewport, including non-uniform rock scale.
      for face in 1:80 loop
        gradient:=transpose(inverse)*Rumoca.Marine.Sailing.Shore.planes[face,1:3];
        magnitude:=sqrt(gradient*gradient);
        faces[face,:]:=cat(1,T*gradient,{delta*Rumoca.Marine.Sailing.Shore.planes[face,1:3]-Rumoca.Marine.Sailing.Shore.planes[face,4]})/magnitude;
      end for;
      bestGap:=margin;bestArm:=zeros(3);bestNormal:=zeros(3);
      for part in 0:PiccardSolids.count loop
        gap:=-1e6;arm:=zeros(3);normal:=zeros(3);
        for face in 1:80 loop
          witness:=if part==0 then PiccardSolids.dome[1:3]-PiccardSolids.dome[4]*faces[face,1:3]
            else piccardSupport(PiccardSolids.primitives[part,:],-faces[face,1:3]);
          planeGap:=witness*faces[face,1:3]+faces[face,4];
          if planeGap>gap then
            gap:=planeGap;arm:=witness;normal:=faces[face,1:3];
          end if;
          if gap>=bestGap then break;end if;
        end for;
        if gap<bestGap then
          bestGap:=gap;bestArm:=arm;bestNormal:=normal;
        end if;
      end for;
      if bestGap<margin then
        // One wrench per boulder avoids counting the same impact on the
        // frame, hull and thruster pods separately.
        arm:=bodyToWorld*bestArm;normal:=bodyToWorld*bestNormal;
        contact:=.Rumoca.Collision.ContactPoint(gap=max(-.06,bestGap),n=normal,armA=arm,armB=zeros(3));
        f:=.Rumoca.Collision.contactForce(contact,velocity+cross(w,arm),material);
        force:=force+f;moment:=moment+cross(arm,f);
      end if;
    end if;
  end for;
end piccardRockContact;
