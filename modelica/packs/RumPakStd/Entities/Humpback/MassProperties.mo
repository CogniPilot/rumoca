// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
model MassProperties "Rigid sections and joint arms measured from their centres of mass"
  parameter Real mb(unit="kg")=7550,mt(unit="kg")=950;
  parameter Real ib(unit="kg.m2")=56500,it(unit="kg.m2")=920;
  constant Real bx(unit="m")=-2.35,tx(unit="m")=1.30;
end MassProperties;
