within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
model TapComparison "Sheet pressure recovery sampled at the virtual taps and compared with the measured workbook"
  extends AC33SectionPressure;
  input Real measured[83,2] "Measured lee and windward pressure coefficients";
  PressureTaps taps(corners=corners,lee=lee,windward=windward) "Tap positions from the workbook";
  output Real tapCp[83,2]=taps.cp "Predicted lee and windward pressure coefficients at the taps";
  output Real tapError[83,2]=taps.cp-measured "Predicted minus measured pressure coefficient";
end TapComparison;
