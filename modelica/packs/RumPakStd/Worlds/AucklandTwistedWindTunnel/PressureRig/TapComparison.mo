within RumPakStd.Worlds.AucklandTwistedWindTunnel.PressureRig;
model TapComparison "Sheet pressure recovery sampled at the virtual taps and compared with the measured workbook"
  extends AC33SectionPressure;
  input Real measured[83,2] "Measured lee and windward pressure coefficients";
  PressureTaps taps(corners=corners,lee=lee,windward=windward) "Tap positions from the workbook";
  output Real tapCp[83,2]=taps.cp "Predicted lee and windward pressure coefficients at the taps";
  output Real tapError[83,2]=taps.cp-measured "Predicted minus measured pressure coefficient";
  annotation(Documentation(info="<html>
<p>Supply <code>measured[83,2]</code> in the same tap order as the predictions. Each row
contains dimensionless leeward and windward coefficients. A positive
<code>tapError</code> means the predicted coefficient exceeds the measurement at that
tap. Identical tables give zero in both columns.</p>
</html>"));
end TapComparison;
