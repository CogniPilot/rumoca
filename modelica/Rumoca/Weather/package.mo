// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Weather "Evaluate decoded weather snapshots using the simulation clock"
  record Conditions "ENU winds and layered cloud and precipitation fields"
    Real east(unit="m/s");
    Real north(unit="m/s");
    Real kelvin(unit="K");
    Real rain "Liquid water precipitation, mm/h";
    Real snow "Frozen precipitation in liquid water equivalent, mm/h";
    Real low(min=0,max=1);
    Real middle(min=0,max=1);
    Real high(min=0,max=1);
  end Conditions;
end Weather;
