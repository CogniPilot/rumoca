within Rumoca.Simulation.Systems;
model RigidContacts "Shared contact response for moving frames and fixed geometry"
  extends Robotics.ContactScene;
  extends Robotics.FrameShapes;
  Robotics.ShellSlot frames[nBodies];
  output Real evaluatedPairs "Pairs reaching narrow-phase geometry";
protected
  Real origin[nBodies,3],worldToBody[nBodies,9],velocity[nBodies,3],spin[nBodies,3];
  Real force[nBodies,3],torque[nBodies,3];
  initial equation
    assert(size(bodyPairs,1)==size(bodyPairs,2) and (size(bodyPairs,1)==0 or size(bodyPairs,1)==nBodies),
      "Collision.bodyPairs must be empty or square with one row per frame");
    for i in 1:size(bodyPairs,1) loop
      for j in i+1:size(bodyPairs,2) loop
        assert(bodyPairs[i,j]==bodyPairs[j,i],"Collision.bodyPairs must be symmetric");
      end for;
    end for;
    for i in 1:nShapes loop
      assert(owner[i]>=1 and owner[i]<=nBodies,"Collision shape has an invalid owner index");
      assert(kind[i]<>Rumoca.Collision.ShapeKind.Plane,"Collision planes must be static scene shapes");
      assert(material[i]>=1 and material[i]<=nMaterials,"Collision shape has an invalid material row");
      assert(group[i]>=1 and group[i]<=nGroups,"Collision shape has an invalid group row");
    end for;
    for i in 1:nBodies loop
      assert(motion[i]<>Robotics.Motion.Static,"Collision requires fixed geometry in the static set");
    end for;
  equation
    for i in 1:nBodies loop
      origin[i,:]=frames[i].position;
      velocity[i,:]=frames[i].velocity;
      spin[i,:]=frames[i].spin;
      worldToBody[i,:]=cat(1,frames[i].rotation[:,1],frames[i].rotation[:,2],frames[i].rotation[:,3]);
      frames[i].wrench=if motion[i]==Robotics.Motion.Dynamic then
        cat(1,force[i,:],torque[i,:]) else zeros(6);
    end for;
    if nBodies>0 then
      (force,torque,evaluatedPairs)=Rumoca.Collision.worldWrenches(origin,worldToBody,velocity,spin,kind,owner,r,T,size,material,group,
        staticKind,staticR,staticT,staticSize,staticMaterial,staticGroup,
        k,d,mu,eps,v_eps,collides,bodyPairs);
    else
      evaluatedPairs=0;
    end if;
end RigidContacts;
