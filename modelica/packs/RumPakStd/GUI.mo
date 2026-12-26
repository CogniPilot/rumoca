within RumPakStd;
package GUI "Control layouts shared by standard entities"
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
