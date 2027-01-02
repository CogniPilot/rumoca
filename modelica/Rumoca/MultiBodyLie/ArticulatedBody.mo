// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package ArticulatedBody "Free acceleration of a floating articulated tree"
  import Symmetric = Rumoca.LinearAlgebra.SymmetricMatrix;
  function centralInertia "Pack and factor a body's constant centre-of-mass inertia tensor"
    input Real tensor[3,3];
    output Real inertia[2,6] "Packed symmetric tensor and lower Cholesky factor";
  protected
    Boolean ok;
  algorithm
    inertia[1,:]:=Symmetric.pack(tensor);
    (inertia[2,:],ok):=Symmetric.choleskyAbsolute(3,inertia[1,:],0);
    assert(ok,"The central inertia tensor must be positive definite");
  end centralInertia;

  function centeredAcceleration "One floating body with its origin at the centre of mass"
    input Real speed[6] "Angular then linear velocity, in body coordinates";
    input Real mass(unit="kg");
    input Real inertia[2,6] "Prepared with centralInertia";
    input Real gravity[3](each unit="m/s2") "Gravity in body coordinates";
    input Real effort[6] "Applied torque then force at the body origin";
    output Real velocityDerivative[6];
  protected
    Real angularMomentum[3], linearMomentum[3], torque[3], force[3], pivot;
    Real x[3], L[6];
  algorithm
    assert(mass>0,"A floating body must have positive mass");
    angularMomentum:=Symmetric.mulVec(inertia[1,:],speed[1:3]);
    linearMomentum:=mass*speed[4:6];
    torque:=effort[1:3]-(cross(speed[1:3],angularMomentum)+cross(speed[4:6],linearMomentum));
    force:=effort[4:6]-cross(speed[1:3],linearMomentum);
    // At the centre of mass the rotational and translational blocks separate.
    // Retain the tree solver's forward and backward substitution order.
    L:=inertia[2,:];
    x[1]:=torque[1]/L[1];
    x[2]:=(torque[2]-L[2]*x[1])/L[3];
    x[3]:=((torque[3]-L[4]*x[1])-L[5]*x[2])/L[6];
    x[3]:=x[3]/L[6];
    x[2]:=(x[2]-L[5]*x[3])/L[3];
    x[1]:=((x[1]-L[2]*x[2])-L[4]*x[3])/L[1];
    pivot:=sqrt(mass);
    velocityDerivative:=cat(1,x,(force/pivot)/pivot+gravity);
  end centeredAcceleration;

  function acceleration "Evaluate an unconstrained floating tree with revolute and prismatic joints"
    input Integer parent[:] "Parent-first tree with body 1 as its free root";
    input Real offset[size(parent,1)-1,3](each unit="m") "Child origin in the parent frame";
    input Real mount[size(parent,1)-1,3,3] "Joint mount to parent rotation";
    input Real axis[size(parent,1)-1,3] "Nonzero joint axes in the mount frames";
    input Real position[size(parent,1)-1] "Joint angle (rad) or displacement (m)";
    input Real speed[size(parent,1)+5] "Root angular and linear velocity in root coordinates, then joint rates";
    input Real inertia[size(parent,1),6,6] "Body spatial inertia at each body origin";
    input Real armature[size(parent,1)-1] "Nonnegative reflected inertia (kg.m2) or mass (kg)";
    input Real gravity[3](each unit="m/s2") "Uniform gravity in root coordinates";
    input Real effort[size(speed,1)] "Root torque then force in the root frame, then joint torques or forces";
    input Boolean prismatic[size(parent,1)-1]=fill(false,size(parent,1)-1);
    input Real bodyWrench[size(parent,1),6]=zeros(size(parent,1),6)
      "Applied torque then force at each body origin in that body's coordinates";
    output Real velocityDerivative[size(speed,1)] "Derivatives of the input velocities in the same coordinates";
  protected
    Integer bodyCount = size(parent,1);
    Integer parentBody;
    Real parentToBody[size(parent,1),3,3];
    Real displacement[size(parent,1),3] "Parent-to-body offset in parent coordinates";
    Real subspace[size(parent,1),6] "Spatial motion per unit joint rate in body coordinates";
    Real unitAxis[3];
    Real jointVelocity[6];
    Real velocity[size(parent,1),6];
    Real biasAcceleration[size(parent,1),6];
    Real bodyAcceleration[size(parent,1),6];
    Real articulatedInertia[size(parent,1),21];
    Real biasWrench[size(parent,1),6];
    Real motionInertia[size(parent,1),6] "Articulated inertia times the joint motion subspace";
    Real inversePivot[size(parent,1)];
    Real jointEffortResidual[size(parent,1)];
    Real axisSquared;
    Real pivot;
    Real reducedInertia[21];
    Real momentum[6];
    Real reducedWrench[6];
    Real parentAcceleration[6];
  algorithm
    assert(bodyCount >= 1 and parent[1] == 0,"Expected a floating root");
    parentToBody := zeros(bodyCount,3,3);
    displacement := zeros(bodyCount,3);
    subspace := zeros(bodyCount,6);
    velocity := zeros(bodyCount,6);
    biasAcceleration := zeros(bodyCount,6);
    bodyAcceleration := zeros(bodyCount,6);
    motionInertia := zeros(bodyCount,6);
    inversePivot := zeros(bodyCount);
    jointEffortResidual := zeros(bodyCount);
    // Pass outward to compute body motion and acceleration from the moving joint frames.
    velocity[1,:] := speed[1:6];
    for i in 2:bodyCount loop
      parentBody := parent[i];
      assert(parentBody >= 1 and parentBody < i,"Expected parent-first ordering");
      axisSquared := axis[i-1,:]*axis[i-1,:];
      assert(axisSquared > 0 and armature[i-1] >= 0,"Expected a nonzero axis and nonnegative armature");
      unitAxis := axis[i-1,:]/sqrt(axisSquared);
      if prismatic[i-1] then
        parentToBody[i,:,:] := transpose(mount[i-1,:,:]);
        displacement[i,:] := offset[i-1,:]+mount[i-1,:,:]*(unitAxis*position[i-1]);
        subspace[i,:] := cat(1,zeros(3),unitAxis);
      else
        parentToBody[i,:,:] := transpose(mount[i-1,:,:]*Math.axisRotation(unitAxis,position[i-1]));
        displacement[i,:] := offset[i-1,:];
        subspace[i,:] := cat(1,unitAxis,zeros(3));
      end if;
      jointVelocity := subspace[i,:]*speed[i+5];
      velocity[i,:] := transformMotion(parentToBody[i,:,:],displacement[i,:],velocity[parentBody,:])+jointVelocity;
      biasAcceleration[i,:] := cat(1,cross(velocity[i,1:3],jointVelocity[1:3]),
        cross(velocity[i,4:6],jointVelocity[1:3])+cross(velocity[i,1:3],jointVelocity[4:6]));
    end for;
    for i in 1:bodyCount loop
      articulatedInertia[i,:] := Symmetric.pack(inertia[i,:,:]);
      momentum := Symmetric.mulVec(articulatedInertia[i,:],velocity[i,:]);
      biasWrench[i,:] := cat(1,cross(velocity[i,1:3],momentum[1:3])+cross(velocity[i,4:6],momentum[4:6]),
        cross(velocity[i,1:3],momentum[4:6]))-bodyWrench[i,:];
    end for;
    // Eliminate one joint at a time and add its reduced inertia and wrench to the parent.
    for i in bodyCount:-1:2 loop
      parentBody := parent[i];
      motionInertia[i,:] := Symmetric.mulVec(articulatedInertia[i,:],subspace[i,:]);
      pivot := subspace[i,:]*motionInertia[i,:]+armature[i-1];
      assert(pivot > 0,"Articulated joint inertia must be positive");
      inversePivot[i] := 1/pivot;
      jointEffortResidual[i] := effort[i+5]-subspace[i,:]*biasWrench[i,:];
      reducedInertia := articulatedInertia[i,:]-inversePivot[i]*Symmetric.outerProduct(motionInertia[i,:]);
      reducedWrench := biasWrench[i,:]+Symmetric.mulVec(reducedInertia,biasAcceleration[i,:])
        +motionInertia[i,:]*(jointEffortResidual[i]*inversePivot[i]);
      articulatedInertia[parentBody,:] := articulatedInertia[parentBody,:]
        +Math.translateInertia(Math.rotateInertia(reducedInertia,parentToBody[i,:,:]),displacement[i,:]);
      biasWrench[parentBody,:] := biasWrench[parentBody,:]+transformWrench(parentToBody[i,:,:],displacement[i,:],reducedWrench);
    end for;
    // Solve the free root once and recover joint accelerations from root to leaves.
    bodyAcceleration[1,:] := Symmetric.solve(articulatedInertia[1,:],effort[1:6]-biasWrench[1,:]);
    velocityDerivative[1:6] := bodyAcceleration[1,:]+cat(1,zeros(3),gravity);
    for i in 2:bodyCount loop
      parentAcceleration := transformMotion(parentToBody[i,:,:],displacement[i,:],bodyAcceleration[parent[i],:])
        +biasAcceleration[i,:];
      velocityDerivative[i+5] := (jointEffortResidual[i]-motionInertia[i,:]*parentAcceleration)*inversePivot[i];
      bodyAcceleration[i,:] := parentAcceleration+subspace[i,:]*velocityDerivative[i+5];
    end for;
    annotation(Documentation(info="<html>
<p>Express the child offset in its parent frame, in metres. The mount rotation maps the
joint frame into the parent frame. Give the nonzero axis in the mount frame and the
spatial inertia about the corresponding body origin.</p>
<p>With a single free body there are six speeds and no joint rates. For a larger tree
append the rates in child order, starting with the joint of body 2.</p>
</html>"));
  end acceleration;

  function blockAcceleration "Free acceleration of a floating tree with prepared multi-axis joints"
    input Integer parent[:];
    input Integer dofCount[size(parent,1)-1] "Number of active columns per joint, in body order";
    input Real parentToBody[size(parent,1)-1,3,3] "Parent-to-body rotation";
    input Real offset[size(parent,1)-1,3] "Parent-to-body displacement in parent coordinates";
    input Real motionSubspace[size(parent,1)-1,6,:] "Active columns map joint rates to body twist";
    input Real jointBias[size(parent,1)-1,6] "Time derivative of the motion subspace times joint rates, in body coordinates";
    input Real speed[:] "Root twist in root coordinates and the concatenated joint rates";
    input Real inertia[size(parent,1),6,6];
    input Real armature[size(parent,1)-1,size(motionSubspace,3),size(motionSubspace,3)]
      "Symmetric nonnegative reflected inertia on active joint axes";
    input Real gravity[3] "Uniform gravity in root coordinates";
    input Real effort[size(speed,1)];
    input Real bodyWrench[size(parent,1),6] = zeros(size(parent,1),6);
    output Real velocityDerivative[size(speed,1)];
  protected
    Integer bodies = size(parent,1);
    Integer width = size(motionSubspace,3);
    Integer first[size(parent,1)];
    Integer p;
    Real subspace[size(parent,1)-1,6,size(motionSubspace,3)];
    Real jointVelocity[6];
    Real velocity[size(parent,1),6];
    Real bias[size(parent,1),6];
    Real inertiaPacked[size(parent,1),21];
    Real wrench[size(parent,1),6];
    Real offsetResponse[size(parent,1)-1,size(motionSubspace,3)];
    Real parentResponse[size(parent,1)-1,size(motionSubspace,3),6];
    Real U[6,size(motionSubspace,3)];
    Real D[size(motionSubspace,3),size(motionSubspace,3)];
    Real rhs[size(motionSubspace,3),7];
    Real response[size(motionSubspace,3),7];
    Real momentum[6];
    Real reduced[21];
    Real reducedWrench[6];
    Real acceleration[size(parent,1),6];
    Real nextAcceleration[6];
    Real jointAcceleration[size(motionSubspace,3)];
    Boolean ok;
  algorithm
    assert(bodies >= 1 and parent[1] == 0 and width >= 1 and width <= 6,
      "Expected a floating root and at most six columns per joint");
    assert(size(speed,1) == 6+sum(dofCount),"Joint counts must match the generalized velocities");
    first := fill(7,bodies);
    velocity := zeros(bodies,6);
    bias := zeros(bodies,6);
    subspace := zeros(bodies-1,6,width);
    inertiaPacked := zeros(bodies,21);
    wrench := zeros(bodies,6);
    offsetResponse := zeros(bodies-1,width);
    parentResponse := zeros(bodies-1,width,6);
    velocity[1,:] := speed[1:6];
    for i in 1:bodies-1 loop
      p := parent[i+1];
      assert(p >= 1 and p <= i and dofCount[i] >= 0 and dofCount[i] <= width,
        "Expected a parent-first tree and valid joint counts");
      first[i+1] := first[i]+dofCount[i];
      jointVelocity := zeros(6);
      for j in 1:width loop
        if j <= dofCount[i] then
          subspace[i,:,j] := motionSubspace[i,:,j];
          jointVelocity := jointVelocity+subspace[i,:,j]*speed[first[i]+j-1];
        end if;
      end for;
      velocity[i+1,:] := transformMotion(parentToBody[i,:,:],offset[i,:],velocity[p,:])+jointVelocity;
      bias[i+1,:] := jointBias[i,:]+cat(1,cross(velocity[i+1,1:3],jointVelocity[1:3]),
        cross(velocity[i+1,4:6],jointVelocity[1:3])+cross(velocity[i+1,1:3],jointVelocity[4:6]));
    end for;
    for i in 1:bodies loop
      inertiaPacked[i,:] := Symmetric.pack(inertia[i,:,:]);
      momentum := Symmetric.mulVec(inertiaPacked[i,:],velocity[i,:]);
      wrench[i,:] := cat(1,cross(velocity[i,1:3],momentum[1:3])+cross(velocity[i,4:6],momentum[4:6]),
        cross(velocity[i,1:3],momentum[4:6]))-bodyWrench[i,:];
    end for;
    for i in bodies-1:-1:1 loop
      p := parent[i+1];
      U := zeros(6,width);
      D := identity(width);
      rhs := zeros(width,7);
      for j in 1:width loop
        if j <= dofCount[i] then
          U[:,j] := Symmetric.mulVec(inertiaPacked[i+1,:],subspace[i,:,j]);
          rhs[j,1:6] := U[:,j];
          rhs[j,7] := effort[first[i]+j-1]-subspace[i,:,j]*wrench[i+1,:];
        end if;
      end for;
      for j in 1:width loop
        for k in j:width loop
          if k <= dofCount[i] then
            D[j,k] := subspace[i,:,j]*U[:,k]+armature[i,j,k];
            D[k,j] := D[j,k];
          end if;
        end for;
      end for;
      // Diagonal scaling keeps translational, rotational and padded axes comparable.
      (response,ok) := Symmetric.solveEquilibrated(D,rhs);
      assert(ok,"Articulated joint block must have positive, independent inertia pivots");
      parentResponse[i,:,:] := response[:,1:6];
      offsetResponse[i,:] := response[:,7];
      reduced := inertiaPacked[i+1,:]-Symmetric.pack(U*parentResponse[i,:,:]);
      reducedWrench := wrench[i+1,:]+Symmetric.mulVec(reduced,bias[i+1,:])+U*offsetResponse[i,:];
      inertiaPacked[p,:] := inertiaPacked[p,:]+
        Math.translateInertia(Math.rotateInertia(reduced,parentToBody[i,:,:]),offset[i,:]);
      wrench[p,:] := wrench[p,:]+transformWrench(parentToBody[i,:,:],offset[i,:],reducedWrench);
    end for;
    acceleration := zeros(bodies,6);
    velocityDerivative := zeros(size(speed,1));
    acceleration[1,:] := Symmetric.solve(inertiaPacked[1,:],effort[1:6]-wrench[1,:]);
    velocityDerivative[1:6] := acceleration[1,:]+cat(1,zeros(3),gravity);
    for i in 1:bodies-1 loop
      nextAcceleration := transformMotion(parentToBody[i,:,:],offset[i,:],acceleration[parent[i+1],:])
        +bias[i+1,:];
      jointAcceleration := offsetResponse[i,:]-parentResponse[i,:,:]*nextAcceleration;
      for j in 1:width loop
        if j <= dofCount[i] then
          velocityDerivative[first[i]+j-1] := jointAcceleration[j];
        end if;
      end for;
      acceleration[i+1,:] := nextAcceleration+subspace[i,:,:]*jointAcceleration;
    end for;
  end blockAcceleration;

protected
  function transformMotion "Move a spatial motion to the attachment frame"
    input Real parentToBody[3,3];
    input Real offset[3];
    input Real motion[6];
    output Real transformed[6];
  algorithm
    transformed := cat(1,parentToBody*motion[1:3],parentToBody*(motion[4:6]+cross(motion[1:3],offset)));
  end transformMotion;

  function transformWrench "Move a spatial wrench to the parent frame"
    input Real parentToBody[3,3];
    input Real offset[3];
    input Real wrench[6];
    output Real transformed[6];
  protected
    Real force[3];
  algorithm
    force := transpose(parentToBody)*wrench[4:6];
    transformed := cat(1,transpose(parentToBody)*wrench[1:3]+cross(offset,force),force);
  end transformWrench;

  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.MultiBodyLie.ArticulatedBody.acceleration\">acceleration</a>
for forward dynamics of an unconstrained tree. Number the free root 1 and place each
parent before its children. Each joint contributes one position, in radians for a
revolute joint or metres for a prismatic joint.</p>
<p>The first six speeds are angular then linear, both resolved in the root frame.
<a href=\"modelica://Rumoca.MultiBodyLie.CenterOfMassFrame\">CenterOfMassFrame</a> uses
a different order and frame for translation.</p>
</html>"));
end ArticulatedBody;
