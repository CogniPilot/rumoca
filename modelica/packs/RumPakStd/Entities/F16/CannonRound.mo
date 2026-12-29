within RumPakStd.Entities.F16;
model CannonRound "Single cannon round with optional visible trail. Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use."
  extends GameProjectile(final guided=false);
  parameter Integer sequence(min=0)=0 "Zero-based round index in this magazine";
  output Boolean tracer=mod(sequence,FleetSetup.tracerPeriod)==0;
end CannonRound;
