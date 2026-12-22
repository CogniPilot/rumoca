within RumPakStd.Entities.Pedestrian;
function walkStep "Slide the actor's horizontal footprint along yawed obstacle boxes"
  input Real startXY[2],floorZ,travel[2],boxes[:,7],radius,height;
  output Real xy[2];
protected
  Real remaining[2],axes[3,3],offset[2],distance,delta,extent,entry,exitTime;
  Real nearTime,farTime,first,normal[2],hitNormal[2];
algorithm
  xy:=startXY;
  remaining:=travel;
  // Sweep to the first face, then keep the tangential displacement.
  // Two independent normals constrain both horizontal degrees of freedom.
  for pass in 1:3 loop
    first:=1;
    hitNormal:={0,0};
    for j in 1:size(boxes,1) loop
      if boxes[j,4]>0 and boxes[j,5]>0 and boxes[j,3]+boxes[j,6]>floorZ+.001
          and boxes[j,3]-boxes[j,6]<floorZ+height then
        axes:=Rumoca.Collision.yawBoxRotation(boxes[j,:]);
        offset:=xy-boxes[j,1:2];
        entry:=-1e30;
        exitTime:=1;
        normal:={0,0};
        for k in 1:2 loop
          distance:=offset*axes[k,1:2];
          delta:=remaining*axes[k,1:2];
          extent:=boxes[j,3+k]+radius;
          if abs(delta)>1e-12 then
            nearTime:=(-sign(delta)*extent-distance)/delta;
            farTime:=(sign(delta)*extent-distance)/delta;
            if nearTime>entry then
              entry:=nearTime;
              normal:=-sign(delta)*axes[k,1:2];
            end if;
            exitTime:=min(exitTime,farTime);
          elseif abs(distance)>=extent then
            exitTime:=-1;
          end if;
        end for;
        if entry>=-1e-9 and entry<=exitTime and entry<first then
          first:=max(0,entry);
          hitNormal:=normal;
        end if;
      end if;
    end for;
    xy:=xy+first*remaining;
    remaining:=(1-first)*(remaining-min(0,remaining*hitNormal)*hitNormal);
  end for;
end walkStep;
