// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Piccard;
package Breach "Vented pressure housing and manual vertical thrust"
  constant Real capacity(unit="m3")=.0032;
  constant Real opening(unit="m2")=.000030;
  constant Real discharge=.62;
  constant Real thrust(unit="N")=24;

  model Response "Equivalent downward command for older plants without a breach input"
    input Real previous,depth,seconds;
    output Real fraction,mass,heave;
  protected
    constant Real gravity=9.80665;
    constant Real density(unit="kg/m3")=1025 "Seawater assumed by the legacy FMU";
    Real head,immersed,rate;
  equation
    head=max(0,depth);
    immersed=min(1,head/.2);
    rate=discharge*opening*immersed*sqrt(2*gravity*head)/capacity;
    fraction=1-(1-previous)*exp(-rate*max(0,seconds));
    mass=density*capacity*fraction;
    heave=-mass*gravity/thrust;
  end Response;
end Breach;
