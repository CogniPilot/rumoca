// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model PlanetPixel "Combine surface reflection and the integrated air column for an orbital display"
  input Real red, green, blue "Linear surface albedo, zero for a ray into space";
  input Real direct "Sunlight incident on the ground";
  input Real throughRed, throughGreen, throughBlue "Atmospheric transmission";
  input Real lightRed, lightGreen, lightBlue "Integrated in-scattering";
  input Real displayPower "One for linear framebuffers, reciprocal gamma for display output";
  output Real displayRed, displayGreen, displayBlue;
equation
  displayRed = max(0, lightRed+throughRed*direct*red)^displayPower;
  displayGreen = max(0, lightGreen+throughGreen*direct*green)^displayPower;
  displayBlue = max(0, lightBlue+throughBlue*direct*blue)^displayPower;
end PlanetPixel;
