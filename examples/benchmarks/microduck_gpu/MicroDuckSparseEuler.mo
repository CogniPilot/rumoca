model MicroDuckSparseEuler
  extends RumPakStd.Entities.Microduck.ArticulatedPlant(
    final useSparseInertia=true,
    contactCount(min=0,max=contactCapacity),
    contactBody(each min=1,each max=RumPakStd.Entities.Microduck.ArticulatedMechanics.bodies),
    final rig=RumPakStd.Entities.Microduck.ArticulatedMechanics.geometry(),
    usePolicyPosition=false,
    final useConstraintDryFriction=false,
    final useConstraintJointLimits=false,
    final useWarmStart=true,
    redeclare function integrateVelocity = Rumoca.MultiBodyLie.Integration.dampedForceEulerVelocity);
end MicroDuckSparseEuler;
