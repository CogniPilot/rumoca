within RumPakCities;
model Charts "Map coverage of the installed city districts"
  parameter Rumoca.GUI.ChartLayer indianapolis(
    world="RumPakCities.Worlds.Indianapolis.World", file="chart.jpg", span=2500,
    west=-6200, south=-3570, east=4520, north=4020);
end Charts;
