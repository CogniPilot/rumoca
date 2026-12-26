within RumPakStd.Systems;
partial model GroundPlacement "Rigid-body gravity and terrain contact for a passive placement"
  parameter Real support[:,3] "Contact samples in body forward-left-up coordinates";
  parameter Rumoca.Collision.Material contactMaterial(k=55000,d=0.9,mu=0.6,eps=0.001);
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=size(support,1));
  extends Rumoca.Simulation.Robotics.Body;
  extends Rumoca.RigidBody.RigidBody6DOF(final g=world.g,
    p_start=spawn.positionENU-{0,0,min(support[:,3])},q_start=spawn.orientation);
protected
  Real offset[nSites,3];
  Real force[nSites,3];
  Real moment[nSites,3];
equation
  for i in 1:nSites loop
    offset[i,:] = R*support[i,:];
    sites[i,:] = p + offset[i,:];
    force[i,:] = Rumoca.Collision.contactForce(
      Rumoca.Collision.ContactPoint(gap=sites[i,3]-world.terrain(sites[i,:],time,worldData),
        n={0,0,1},armA=offset[i,:],armB=zeros(3)),
      v_w + cross(R*omega,offset[i,:]),contactMaterial);
    moment[i,:] = cross(support[i,:],transpose(R)*force[i,:]);
  end for;
  F_b = transpose(R)*{sum(force[:,j]) for j in 1:3};
  M_b = {sum(moment[:,j]) for j in 1:3};
  rendered.pose.r = p;
  rendered.pose.q = Rumoca.LieGroups.SO3.Quat.normalize(q);
  annotation(Documentation(info="<html><p>Integrates a passive rigid body using
    gravity and compliant contact at the supplied body-local support samples.
    The terrain model supplies the height at each sample. This model
    approximates the terrain locally with upward-facing contact normals.</p></html>"));
end GroundPlacement;
