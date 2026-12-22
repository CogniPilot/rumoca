within RumPakStd.Entities.Humanoid.Microduck;
function airLoad "Estimated drag of the exposed trunk and head"
  input Real wind[3],velocity[3],rotation[3,3],omega[3];
  input Real immersion=0;
  output Real effort[6] "World force and trunk-local moment";
algorithm
  effort := (1-immersion)*Rumoca.RigidBody.Aerodynamics.baseLoad(
    wind,velocity,rotation,omega,{0,0,.035},{.012,.009,.009});
end airLoad;
