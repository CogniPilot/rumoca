// SPDX-License-Identifier: Apache-2.0
within Rumoca.Worlds.Ocean;
model MicroDuckSolidBoardwalkSystem "Ocean MicroDuck with native finite solid deck contacts"
  extends MicroDuckBoardwalkSystem(plant(
    final useSolidPlankContacts=true,
    final useConstraintDryFriction=true));
end MicroDuckSolidBoardwalkSystem;
