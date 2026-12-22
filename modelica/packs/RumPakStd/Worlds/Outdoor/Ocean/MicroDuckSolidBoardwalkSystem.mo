// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Outdoor.Ocean;
model MicroDuckSolidBoardwalkSystem "Ocean MicroDuck with native finite solid deck contacts"
  extends MicroDuckBoardwalkSystem(plant(
    final useSolidPlankContacts=true,
    final useConstraintDryFriction=true));
end MicroDuckSolidBoardwalkSystem;
