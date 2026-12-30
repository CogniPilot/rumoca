within Rumoca.Collision;
function meshObstacleLoad "Contact wrench on hull surfaces against the world's registered box obstacles"
  import Geometry = Rumoca.Collision;
  input Real position[3],rotation[3,3],velocity[3],spin[3],hulls[:,:,:];
  input Integer triangles[:,3] "One-based triangle indices shared by the hull meshes";
  input Real boxes[:,7],
    boxVelocities[size(boxes,1),3],radius;
  input Real stiffness(unit="N/m",min=0)=50000 "Normal stiffness per hull and obstacle";
  output Real wrench[6];
protected
  Real vertices[size(hulls,2),3],boxCenter[3],boxAxes[3,3],toBox[3,3];
  Real origin[3],planes[6,4],arm[3],worldNormal[3],force[3];
  Geometry.ContactPoint hit,best;
algorithm
  wrench:=zeros(6);
  for i in 1:size(boxes,1) loop
    boxCenter:=boxes[i,1:3]-position;
    if min(boxes[i,4:6])>0 and max(abs(boxCenter)-Geometry.yawBoxHalfBounds(boxes[i,:]))<=radius then
      boxAxes:=Geometry.yawBoxRotation(boxes[i,:]);
      origin:=boxAxes*boxCenter;
      toBox:=boxAxes*rotation;
      planes:=[1,0,0,boxes[i,4]+origin[1];-1,0,0,boxes[i,4]-origin[1];
        0,1,0,boxes[i,5]+origin[2];0,-1,0,boxes[i,5]-origin[2];
        0,0,1,boxes[i,6]+origin[3];0,0,-1,boxes[i,6]-origin[3]];
      for h in 1:size(hulls,1) loop
        for j in 1:size(hulls,2) loop
          vertices[j,:]:=toBox*hulls[h,j,:];
        end for;
        best:=Geometry.ContactPoint(0,zeros(3),zeros(3),zeros(3));
        for f in 1:size(triangles,1) loop
          hit:=Geometry.triangleConvex({vertices[triangles[f,k],:] for k in 1:3},planes,origin);
          if hit.gap<best.gap then best:=hit; end if;
        end for;
        if best.gap<0 then
          arm:=transpose(boxAxes)*best.armA;
          worldNormal:=transpose(boxAxes)*best.n;
          force:=Geometry.forceAtGap(best.gap,worldNormal,velocity+cross(spin,arm)-boxVelocities[i,:],
            stiffness,.7,.38,1e-6,.08);
          wrench:=wrench+cat(1,force,cross(arm,force));
        end if;
      end for;
    end if;
  end for;
  annotation(Inline=false);
end meshObstacleLoad;
