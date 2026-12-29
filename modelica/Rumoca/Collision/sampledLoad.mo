within Rumoca.Collision;
function sampledLoad "Deepest terrain or box reaction at each point on a rigid shell"
  input Real position[3],rotation[3,3],velocity[3],spin[3] "Pose and twist in world axes";
  input Real sites[:,4] "Body coordinates and damping per quadrature point";
  input Real boxes[:,7] "World centre, half dimensions and yaw";
  input Real radius "Radius enclosing the shell about its origin";
  input Real boxVelocity[:,3] "Prescribed support velocities, ENU";
  input Real surface[size(sites,1),4] "Terrain normal and signed gap per point";
  output Real wrench[6] "World force and moment about the shell origin";
protected
  Real arm[3],speed[3],supportVelocity[3],normal[3],response[5],extent[3],lo[3],hi[3];
  ContactPoint hit;
  Integer support;
  Boolean nearby;
algorithm
  assert(size(boxes,1)==size(boxVelocity,1),"Each support needs a velocity");
  wrench:=zeros(6);
  lo:=position+fill(radius,3);
  hi:=position-fill(radius,3);
  nearby:=false;
  for i in 1:size(boxes,1) loop
    extent:=yawBoxHalfBounds(boxes[i,:]);
    if min(boxes[i,4:6])>0 and max(abs(position-boxes[i,1:3])-extent)<=radius then
      nearby:=true;
      for j in 1:3 loop
        lo[j]:=min(lo[j],boxes[i,j]-extent[j]);
        hi[j]:=max(hi[j],boxes[i,j]+extent[j]);
      end for;
    end if;
  end for;
  if not nearby and min(surface[:,4])>=0 then return;end if;
  for i in 1:size(sites,1) loop
    arm:=rotation*sites[i,1:3];
    (hit,support,supportVelocity):=surfacePoint(position,arm,0,position[3]+arm[3]-surface[i,4],boxes,
      nearby and min(position+arm-lo)>=0 and min(hi-position-arm)>=0,boxVelocity);
    if hit.gap<0 then
      speed:=velocity+cross(spin,arm)-supportVelocity;
      normal:=if support>0 then hit.n else surface[i,1:3];
      response:=skinForce(hit.gap,normal,speed,sites[i,4]);
      wrench:=wrench+cat(1,response[1:3],cross(arm,response[1:3]));
    end if;
  end for;
  annotation(Inline=false);
end sampledLoad;
