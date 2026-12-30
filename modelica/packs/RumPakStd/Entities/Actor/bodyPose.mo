within RumPakStd.Entities.Actor;
function bodyPose "World poses of the ten rigid segments of an adult figure"
  input Real origin[3],orientation[4],stride "Stride swing in radians";
  input Boolean riding=false;
  input Real hike(min=0,max=1)=0 "Recline from sitting to hiking out";
  input Real scale=1;
  output Real links[linkCount,7];
protected
  Real link[4];
algorithm
  for i in 1:linkCount loop
    link:=Rumoca.Rendering.StreetView.segment(i,stride,riding,hike);
    links[i,:]:=cat(1,origin+Rumoca.LieGroups.SO3.Quat.rotate(orientation,scale*link[1:3]),
      Rumoca.LieGroups.SO3.Quat.product(orientation,{cos(link[4]/2),0,sin(link[4]/2),0}));
  end for;
end bodyPose;
