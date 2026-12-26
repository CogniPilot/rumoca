within RumPakStd;
package GUI "Standard world instruments and entity controls"
  model Charts "Survey extents of the standard worlds in their local east and north axes"
    import Rumoca.GUI.ChartLayer;
    parameter Rumoca.GUI.MapStyle style;
    parameter ChartLayer ocean(span=350, bathymetry=true, world="RumPakStd.Worlds.Ocean.World", west=-250, south=-250, east=250, north=250);
    parameter ChartLayer airport(span=2500, file="chart.jpg", world="RumPakStd.Worlds.PurdueAirport.World", west=-11900, south=-9950, east=12100, north=10050);
    parameter ChartLayer city(span=80, world="RumPakStd.Worlds.City.World", west=-72, south=-48, east=72, north=48);
    parameter ChartLayer farm(span=360, world="RumPakStd.Worlds.Farm.World", west=-640, south=-520, east=520, north=640);
    parameter ChartLayer park(span=380, world="RumPakStd.Worlds.McAllisterPark.World", west=-640, south=-520, east=520, north=640);
    parameter ChartLayer basin(span=45, world="RumPakStd.Worlds.IihrWaveBasin.Basin", west=-8, south=-14, east=40, north=14);
    parameter ChartLayer tunnel(span=24, world="RumPakStd.Worlds.AucklandTwistedWindTunnel.TestSection", west=-12, south=-8, east=12, north=8);
  end Charts;

  model Powerboat "Shared single-lever helm"
    import Rumoca.GUI.Control;
    import Rumoca.GUI.Readout;
    parameter Control power(id="throttleLever",label="Ahead or astern",gesture="axis",
      key="KeyW",negativeKey="KeyS",alternate="ArrowUp",negativeAlternate="ArrowDown");
    parameter Control wheel(id="helmLever",label="Port or starboard",gesture="axis",
      key="KeyA",negativeKey="KeyD",alternate="ArrowLeft",negativeAlternate="ArrowRight");
    parameter Readout speed(outputName="speed",label="Speed",displayUnit="kt",factor=1.94384449244,precision=1);
    parameter Readout engine(outputName="rpm",label="Engine",displayUnit="rpm");
    parameter Readout fuel(outputName="fuel",label="Fuel",displayUnit="L",precision=1);
  end Powerboat;
end GUI;
