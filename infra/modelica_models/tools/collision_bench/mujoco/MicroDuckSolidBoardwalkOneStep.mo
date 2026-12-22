// SPDX-License-Identifier: Apache-2.0
model MicroDuckSolidBoardwalkOneStep "One physics substep of the native convex deck plant"
  extends RumPakStd.Worlds.Outdoor.Ocean.MicroDuckBoardwalkPlant(
    final physicsStepsPerTick=1,
    final useSolidPlankContacts=true,
    final useConstraintDryFriction=true);
end MicroDuckSolidBoardwalkOneStep;
