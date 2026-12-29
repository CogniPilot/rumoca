// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetPiece "Visible equipment for one airborne piece in the committed match"
  input Real missile, tracer;
  output Real AIM9X, CannonRound, Tracer "Visibility by named equipment mesh";
equation
  AIM9X = noEvent(if missile > 0 then 1 else 0);
  CannonRound = 1 - AIM9X;
  Tracer = noEvent(if tracer > 0 then CannonRound else 0);
end FleetPiece;
