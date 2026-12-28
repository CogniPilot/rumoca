within Rumoca.Simulation.Systems;
model SurfaceContacts "World contact witnesses for a compound sphere collider"
  import Shapes=Rumoca.Collision;
  parameter Integer nProbes(min=1);
  parameter Integer nObstacles(min=0)=0;
  parameter Real margin(unit="m",min=0)=0 "Report nearby surfaces within the solver activation distance";
  input Real position[3] "Rigid-body origin in world coordinates";
  input Real offsets[nProbes,3] "World displacement from the body origin to each sphere centre";
  input Real radii[nProbes];
  input Real enclosure "Radius of a sphere containing all the probes";
  input Real terrain[nProbes] "World terrain height at each sphere centre";
  input Real boxes[nObstacles,7] "World boxes in centre, half-extents, yaw order";
  output Real witnesses[nProbes,7] "Signed gap, world normal, and contact arm from the body origin";

protected
  Real obstacleCandidate=noEvent(if nearBox(position,enclosure+margin,boxes) then 1 else 0);

  function nearBox "Conservatively cull boxes against the entire compound collider"
    input Real origin[3], radius, boxes[:,7];
    output Boolean overlap;
  protected
    Real half[3];
  algorithm
    overlap:=false;
    for i in 1:size(boxes,1) loop
      half:=boxes[i,4:6];
      if min(half)>0 and Shapes.sphereBoundsOverlap(origin,radius,boxes[i,1:3],sqrt(half*half)) then
        overlap:=true;
        return;
      end if;
    end for;
  end nearBox;

  function witness "Deepest terrain or box witness at one probe"
    input Real origin[3], arm[3], radius, ground, boxes[:,7], obstacleCandidate;
    input Real margin;
    output Real row[7];
  protected
    Real box[7], half[3];
    Shapes.ContactPoint contact,candidate;
  algorithm
    contact:=Shapes.planeSphere({0,0,ground},{0,0,1},origin,arm,radius);
    if obstacleCandidate>0.5 then
      for i in 1:size(boxes,1) loop
        box:=boxes[i,:];
        half:=Shapes.yawBoxHalfBounds(box)+fill(radius+margin,3);
        if min(box[4:6])>0 and max(abs(origin+arm-box[1:3])-half)<=0 then
          candidate:=Shapes.sphereBox(origin,arm,radius,box[1:3],zeros(3),Shapes.yawBoxRotation(box),box[4:6]);
          if candidate.gap<contact.gap then
            contact:=candidate;
          end if;
        end if;
      end for;
    end if;
    row:=cat(1,{contact.gap},contact.n,contact.armA);
  end witness;

equation
  for i in 1:nProbes loop
    witnesses[i,:]=witness(position,offsets[i,:],radii[i],terrain[i],boxes,obstacleCandidate,margin);
  end for;
end SurfaceContacts;
