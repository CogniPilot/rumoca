// SPDX-License-Identifier: Apache-2.0
model MicroDuckPrimalStepProbe "Articulated arena step with inertia-scaled primal Newton convergence"
  extends ArticulatedStepProbe(final scaledTolerance = 1e-13);
end MicroDuckPrimalStepProbe;
