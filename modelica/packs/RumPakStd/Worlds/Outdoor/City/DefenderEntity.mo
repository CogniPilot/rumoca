within RumPakStd.Worlds.Outdoor.City;
model DefenderEntity "The City Defender as a separately stepped entity"
  Rumoca.Simulation.Core.CommandedSlot commanded(n=3, u=zeros(3));
  Rumoca.Simulation.Core.RenderedPort rendered(maxLinks=4);
protected
  DefenderDrive defender(
    drive=commanded.u[1],
    brake=commanded.u[2],
    steering=commanded.u[3]);
equation
  connect(defender.system.rendered, rendered);
end DefenderEntity;
