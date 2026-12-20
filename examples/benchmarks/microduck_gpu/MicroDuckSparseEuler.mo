model MicroDuckSparseEuler
  extends Rumoca.Systems.Humanoid.Microduck.ArticulatedPlant(
    final useSparseInertia=true,
    contactCount(min=0,max=contactCapacity),
    contactBody(each min=1,each max=Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics.bodies),
    final rig=Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics.geometry(),
    usePolicyPosition=false,
    final useConstraintDryFriction=false,
    final useConstraintJointLimits=false,
    final useWarmStart=true,
    redeclare function integrateVelocity = Rumoca.MultiBodyLie.Integration.dampedForceEulerVelocity);
end MicroDuckSparseEuler;
