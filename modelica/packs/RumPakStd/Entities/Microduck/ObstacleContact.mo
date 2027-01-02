within RumPakStd.Entities.Microduck;
package ObstacleContact "Static island obstacle contact on the MicroDuck's articulated links"
  constant Integer slots=6 "Nearby boxes or capsule sections sent by the island scene";

  function boxContact
    input Real body[7],box[7];
    output Rumoca.Collision.ContactPoint point;
  protected
    Real direction[3],length;
  algorithm
    direction:=body[4:6]-body[1:3];
    length:=sqrt(direction*direction);
    point:=Rumoca.Collision.capsuleBox(zeros(3),body[1:3]+.5*direction,if length>0 then direction/length else {0,0,1},
      .5*length,body[7],zeros(3),box[1:3],Rumoca.Collision.yawBoxRotation(box),box[4:6]);
  end boxContact;

  function loads
    input Real shapes[:,7],origin[size(shapes,1),3],velocity[size(shapes,1),3],angular[size(shapes,1),3];
    input Real boxes[slots,7],trunks[slots,7];
    output Real wrench[size(shapes,1),6];
    output Real status[3] "Link contacts, maximum penetration in metres and peak load in newtons";
  protected
    Real body[7],box[7],trunk[7],bounds[6],trunkBounds[slots,6],boxBound[slots,3];
    Real arm[3],motion[3],slip[3],force[3],rate,depth,normalLoad;
    Rumoca.Collision.ContactPoint current,candidate;
  algorithm
    wrench:=zeros(size(shapes,1),6);status:=zeros(3);
    if max(boxes[:,6])<=0 and max(trunks[:,7])<=0 then return;end if;
    trunkBounds:=zeros(slots,6);boxBound:=zeros(slots,3);
    for obstacle in 1:slots loop
      trunkBounds[obstacle,:]:=Rumoca.Collision.capsuleAabb(trunks[obstacle,:]);
      box:=boxes[obstacle,:];
      boxBound[obstacle,:]:=Rumoca.Collision.yawBoxHalfBounds(box);
    end for;
    for link in 1:size(shapes,1) loop
      body:=shapes[link,:];
      bounds:=Rumoca.Collision.capsuleAabb(body);
      current:=Rumoca.Collision.ContactPoint(0,{0,0,1},zeros(3),zeros(3));
      for obstacle in 1:slots loop
        box:=boxes[obstacle,:];trunk:=trunks[obstacle,:];
        if box[6]>0 and Rumoca.Collision.aabbOverlap(bounds[1:3],bounds[4:6],
            box[1:3]-boxBound[obstacle,:],box[1:3]+boxBound[obstacle,:]) then
          candidate:=boxContact(body,box);
          if candidate.gap<current.gap then current:=candidate;end if;
        end if;
        if trunk[7]>0 and Rumoca.Collision.aabbOverlap(bounds[1:3],bounds[4:6],
            trunkBounds[obstacle,1:3],trunkBounds[obstacle,4:6]) then
          candidate:=Rumoca.Collision.capsuleEndpoints(body,trunk);
          if candidate.gap<current.gap then current:=candidate;end if;
        end if;
      end for;
      if current.gap<0 then
        // Adjacent capsule sections share bark at the seams. A single
        // witness per link keeps their overlap from multiplying the load.
        arm:=current.armA-origin[link,:];
        motion:=velocity[link,:]+cross(angular[link,:],arm);
        rate:=motion*current.n;
        slip:=motion-rate*current.n;
        depth:=-current.gap;
        normalLoad:=4200*min(.035,depth)*max(0,min(2.5,1-2.5*rate));
        force:=Rumoca.Collision.regularizedSlidingForce(current.n,slip,normalLoad,.28,sqrt(.025));
        wrench[link,:]:=cat(1,force,cross(arm,force));
        status:={status[1]+1,max(status[2],depth),max(status[3],normalLoad)};
      end if;
    end for;
  end loads;
  annotation(Documentation(info="<html>
<p>The scene supplies six slots for nearby boxes or capsule sections. Use
<code>boxContact</code> for a single pair and <code>loads</code> to combine contacts for
articulated links.</p>
</html>"));
end ObstacleContact;
