within RumPakStd.Entities.F16;
model AIM9X "AIM-9X Sidewinder. Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use."
  extends Rumoca.Simulation.Robotics.MountedEntity;
  model Released "Free game piece after separation. Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use."
    extends GameProjectile(final guided=true);
  end Released;
equation
  rendered.nLinks=0;
  annotation(Documentation(info="<html><p>Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.</p><p>The match keeps the same entity id when replacing the mount with Released at a committed tick.</p></html>"));
end AIM9X;
