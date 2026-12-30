within Rumoca.Simulation.Systems;
model SurfaceContacts "World contact witnesses for a compound sphere collider"
  import Shapes=Rumoca.Collision;
  parameter Integer nProbes(min=1);
  parameter Integer nObstacles(min=0)=0;
  parameter Real lookAhead(unit="m")=0 "Extra broad-phase reach when sampling contact planes";
  input Real position[3] "Rigid-body origin in world coordinates";
  input Real offsets[nProbes,3] "World displacement from the body origin to each sphere centre";
  input Real radii[nProbes];
  input Real enclosure "Radius of a sphere containing all the probes";
  input Real terrain[nProbes] "World terrain height at each sphere centre";
  input Real boxes[nObstacles,7] "World boxes in centre, half-extents, yaw order";
  input Real terrainNormals[nProbes,3]=fill({0,0,1},nProbes) "Unit normal at each terrain sample";
  input Real boxVelocity[nObstacles,3]=zeros(nObstacles,3) "Support velocities in world axes";
  output Real supportVelocity[nProbes,3]=hits[:,8:10] "Velocity of the selected surface at each probe";
  output Real witnesses[nProbes,7]=hits[:,1:7] "Signed gap, world normal, and contact arm from the body origin";

protected
  Real hits[nProbes,10];

public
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
    input Real origin[3], arm[3], radius, ground, boxes[:,7];
    input Real normal[3],velocities[:,3],padding;
    output Real row[10];
  protected
    Shapes.ContactPoint contact;
    Integer support;
    Real supportVelocity[3];
  algorithm
    (contact,support,supportVelocity):=Shapes.surfacePoint(origin,arm,radius+padding,ground,boxes,true,velocities);
    if support>0 then
      row:=cat(1,{contact.gap+padding},contact.n,contact.armA+padding*contact.n,supportVelocity);
    else
      row:=cat(1,{contact.gap+padding},normal,arm-radius*normal,zeros(3));
    end if;
  end witness;

  function sampleProbes "One broad-phase test and one witness per probe"
    input Real origin[3],arms[:,3],radii[:],ground[:],boxes[:,7],normals[:,3],velocities[:,3];
    input Real enclosure,padding;
    output Real samples[size(arms,1),10];
  protected
    Boolean candidate;
  algorithm
    // A distant scene need not pass the box and velocity tables to each probe.
    candidate:=nearBox(origin,enclosure+padding,boxes);
    for i in 1:size(arms,1) loop
      samples[i,:]:=if size(boxes,1)==0 then cat(1,
        {origin[3]+arms[i,3]-ground[i]-radii[i]},normals[i,:],
        arms[i,:]-radii[i]*normals[i,:],zeros(3))
        elseif candidate then witness(origin,arms[i,:],radii[i],ground[i],boxes,normals[i,:],velocities,padding)
        else cat(1,{(origin[3]-ground[i])+(arms[i,3]-(radii[i]+padding))+padding},
          normals[i,:],arms[i,:]-radii[i]*normals[i,:],zeros(3));
    end for;
  end sampleProbes;
equation
  hits=sampleProbes(position,offsets,radii,terrain,boxes,terrainNormals,boxVelocity,enclosure,lookAhead);
  annotation(Documentation(info="<html>
<h4>Reading contact geometry</h4>
<p>Represent the body with a set of spheres. Specify the centre of each sphere as a world-axis offset from <code>position</code>. Choose <code>enclosure</code> large enough to bound every sphere so nearby obstacles remain in the search.</p>
<p>Each <code>witnesses</code> row holds a signed gap, a world normal and the vector from the body origin to the contact point. Use <code>supportVelocity</code> to compute relative motion when the supporting surface moves.</p>
</html>"));
end SurfaceContacts;
