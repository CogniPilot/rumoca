within Rumoca.GNSS;
function traceL1Paths "Direct visibility and one-bounce image-method paths for an L1 satellite"
  input GpsSky sky;
  input Real antenna[3](each unit="m");
  input Real surfaces[:,15] "World facade rows issued by packSurface";
  input Real elevationMask(unit="rad") = 0;
  output Real paths[size(surfaces,1)+1,6] "Rows are excess length, amplitude, phase and ENU bounce position";
  output Integer casts "Occlusion queries performed, excluding image-plane intersections";
protected
  Real satellite[3],image[3],point[3],normal[3],leg[3];
  Real antennaSide,satelliteSide,excess;
  Boolean hit;
  Boolean distinct;
algorithm
  paths := zeros(size(surfaces,1)+1,6);
  casts := 0;
  if not sky.healthy or not sky.inFitInterval or sky.elevation <= elevationMask then
    return;
  end if;
  satellite := antenna+sky.range*sky.lineOfSightEnu;
  if size(surfaces,1) > 0 then
    casts := 1;
  end if;
  if not blockedSegment(antenna,satellite,surfaces) then
    paths[1,2] := 1;
  end if;
  for wall in 1:size(surfaces,1) loop
    normal := surfaces[wall,10:12];
    antennaSide := (antenna-surfaces[wall,1:3])*normal;
    satelliteSide := (satellite-surfaces[wall,1:3])*normal;
    if antennaSide*satelliteSide > 0 and surfaces[wall,13] > 0 then
      image := antenna-2*antennaSide*normal;
      (hit,point) := surfaceIntersection(image,satellite,surfaces[wall,:]);
      if hit then
        distinct := true;
        for earlier in 1:wall-1 loop
          leg := paths[earlier+1,4:6]-point;
          if paths[earlier+1,2] > 0 and leg*leg < 1e-10 then
            distinct := false;
          end if;
        end for;
        if distinct then
          casts := casts+1;
          if not blockedSegment(antenna,point,surfaces,wall) then
            casts := casts+1;
            if not blockedSegment(point,satellite,surfaces,wall) then
              leg := satellite-image;
              excess := max(0,sqrt(leg*leg)-sky.range);
              paths[wall+1,:] := cat(1,{excess,surfaces[wall,13]*sky.range/(sky.range+excess),
                surfaces[wall,14]-2*Modelica.Constants.pi*excess/l1Wavelength},point);
            end if;
          end if;
        end if;
      end if;
    end if;
  end for;
end traceL1Paths;
