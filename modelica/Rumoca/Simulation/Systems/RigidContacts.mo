within Rumoca.Simulation.Systems;
model RigidContacts "Shared contact response for moving frames and fixed geometry"
  extends Robotics.ContactScene;
  extends Robotics.FrameShapes;
  parameter Integer nMoving(min=0)=0 "Prescribed boxes registered by world systems";
  Robotics.ObstacleBoxesSlot moving(final nBoxes=nMoving);
  parameter Integer movingEntity[nMoving](each min=0)={i for i in 1:nMoving};
  parameter Integer movingShape[nMoving](each min=1)=fill(1,nMoving);
  function worldToBox "ENU axes to box axes"
    input Real yaw(unit="rad");
    output Real rotation[3,3];
  algorithm
    rotation:=[cos(yaw),sin(yaw),0; -sin(yaw),cos(yaw),0; 0,0,1];
  end worldToBox;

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
        cat(1,staticKind,fill(Rumoca.Collision.ShapeKind.Box,nMoving)),
        cat(1,staticR,moving.boxes[:,1:3]),cat(1,staticT,{worldToBox(moving.boxes[i,7]) for i in 1:nMoving}),
        cat(1,staticSize,moving.boxes[:,4:6]),cat(1,staticMaterial,fill(1,nMoving)),cat(1,staticGroup,fill(1,nMoving)),
        k,d,mu,eps,v_eps,collides,bodyPairs,cat(1,zeros(nStatic,3),moving.velocities));
    else
      evaluatedPairs=0;
    end if;
  annotation(Documentation(info="<html>
<h4>Connecting moving bodies</h4>
<p>Connect each moving frame through a <a href=\"modelica://Rumoca.Simulation.Robotics.ShellPort\">Shell port</a>. The system uses frame poses and velocities, the shapes assigned to each body and the fixed geometry of the scene. Prescribed boxes can also be supplied through <code>moving</code>.</p>
<p>Read the resultant force and moment through each frame’s <code>wrench</code>. When profiling a large scene, <code>evaluatedPairs</code> counts the pairs that reached the detailed geometry calculation.</p>
</html>"));
end RigidContacts;
