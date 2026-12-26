within RumPakStd.Worlds.Ocean;
model FlightEnvironment "Air and terrain for aircraft without a hull, wave sampler or wake source"
  extends HarborAtmosphere(final nData=3, redeclare model Wind=Rumoca.Marine.Environment.WindProbe);
equation
  data=wind.boatWind;
end FlightEnvironment;
