within Rumoca.Collision;
function yawBoxSupportHeight "Highest solid top beneath an ENU station, including terrain"
  input Real station[3];
  input Real terrain;
  input Real boxes[:,7] "Centre, half extents and yaw";
  output Real height;
protected
  Real top, reach, localPoint[3];
algorithm
  height := terrain;
  for k in 1:size(boxes,1) loop
    top := boxes[k,3] + boxes[k,6];
    reach := boxes[k,4] + boxes[k,5];
    if top > height and top <= station[3] and boxes[k,6] > 0
        and abs(station[1]-boxes[k,1]) <= reach and abs(station[2]-boxes[k,2]) <= reach then
      localPoint := yawBoxRotation(boxes[k,:]) * (station - boxes[k,1:3]);
      if abs(localPoint[1]) <= boxes[k,4] and abs(localPoint[2]) <= boxes[k,5] then
        height := top;
      end if;
    end if;
  end for;
end yawBoxSupportHeight;
