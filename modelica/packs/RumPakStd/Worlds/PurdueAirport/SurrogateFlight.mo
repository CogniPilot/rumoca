within RumPakStd.Worlds.PurdueAirport;
model SurrogateFlight "Reduced F-16 flight dynamics with the shared airport, landing gear and cockpit"
  extends Flight(final useSurrogate=true);
  annotation(__rumoca(Solver(FixedStep=0.04)), experiment(Solver="fixed-step",Interval=0.04));
end SurrogateFlight;
