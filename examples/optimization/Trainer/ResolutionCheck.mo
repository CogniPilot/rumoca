// SPDX-License-Identifier: Apache-2.0
within Trainer;
model ResolutionCheck "Repeat the wing lattice and spar discretization checks at one cruise design"
  parameter Real speed=56.59 "True airspeed [m/s]";
  parameter Real initialDesign[nDesign]=baseline "Normalized design";
initial algorithm
  writeRow("resolution.csv","check",accuracyStudy(initialDesign,speed));
end ResolutionCheck;
