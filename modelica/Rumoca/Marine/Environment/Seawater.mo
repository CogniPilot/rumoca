within Rumoca.Marine.Environment;
model Seawater "Reference-pressure seawater for shallow incompressible flow"
  input Real temperature(unit="degC");
  input Real salinity(unit="1") "Dissolved salt mass fraction";
  output Real density(unit="kg/m3");
  output Real dynamicViscosity(unit="Pa.s");
  output Real kinematicViscosity(unit="m2/s");
protected
  Real pureWaterViscosity, correctionA, correctionB;
equation
  pureWaterViscosity = 4.2844e-5 + 1/(0.157*(temperature + 64.993)^2 - 91.296);
  correctionA = 1.541 + temperature*(0.01998 - 9.520e-5*temperature);
  correctionB = 7.974 + temperature*(-0.07561 + 4.724e-4*temperature);
  dynamicViscosity = pureWaterViscosity*(1 + salinity*(correctionA + correctionB*salinity));
  density = 999.9 + temperature*(0.02034 + temperature*(-0.006162 +
    temperature*(2.261e-5 - 4.657e-8*temperature))) +
    salinity*(802 + temperature*(-2.001 + temperature*(0.01677 - 3.060e-5*temperature))) -
    1.613e-5*(salinity*temperature)^2;
  kinematicViscosity = dynamicViscosity/density;
  annotation(Documentation(info="<html>
<p>Provide temperature in degrees Celsius and salt mass as a fraction of the total mass.
For 35 g of salt per kg of solution, enter 0.035. Divide dynamic viscosity in Pa·s by
density in kg/m³ to check kinematic viscosity in m²/s. The correlations use reference
pressure and omit variation with depth.</p><p>Sharqawy, Lienhard and Zubair (2010),
    equations 8, 22 and 23. <a href=\"https://doi.org/10.5004/dwt.2010.1079\">Thermophysical properties of seawater</a>.</p></html>"));
end Seawater;
