// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetMount "Visible equipment at one of Flight.carried's local entity poses"
  input Real entityId "Carried entity ID, 2 through 7, port first in each pair";
  input Real rack "Six occupied bits from the committed match record";
  input Real portHealth, starboardHealth "Remaining integrity of each wing";
  output Real AIM9X, Pylon "Visibility by named equipment mesh";
protected
  Real slot, pairIndex, occupied, wingHealth;
equation
  slot = entityId - 2;
  pairIndex = noEvent(floor(slot / 2));
  wingHealth = noEvent(if slot - 2 * pairIndex < 1 then portHealth else starboardHealth);
  occupied = noEvent(floor(rack / (2 ^ min(5, max(0, slot)))));
  AIM9X = noEvent(if slot >= 0 and slot < 6 then occupied - 2 * floor(occupied / 2) else 0);
  // Wing-tip rails are part of the airframe. Only the inner pairs have pylons.
  Pylon = noEvent(if slot >= 2 and slot < 6 and wingHealth > 0 then 1 else 0);
end FleetMount;
