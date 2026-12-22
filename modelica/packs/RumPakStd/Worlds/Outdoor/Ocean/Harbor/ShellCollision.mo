within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
model ShellCollision "Ocean static contacts for a hull with weighted shell samples"
  extends Rumoca.Simulation.Systems.Collision;
  outer RumPakStd.Worlds.Outdoor.Ocean.World world;
  parameter Integer nSites(min=1);
  parameter Real sites[nSites,4] "Body position and damping weight per contact";
  final parameter Real radius=sqrt(max({sites[i,1:3]*sites[i,1:3] for i in 1:nSites}));
  Rumoca.Simulation.Robotics.ShellSlot shell;
equation
  shell.wrench=noEvent(staticLoad(shell.position,shell.rotation,shell.velocity,shell.spin,sites,world.landing.boxes,radius));
end ShellCollision;
