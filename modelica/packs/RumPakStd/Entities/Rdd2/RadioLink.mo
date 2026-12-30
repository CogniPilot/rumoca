within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

model RadioLink "Free-space radio signal received at the launch point"
  parameter Real transmitterPowerDbm = 20;
  parameter Real transmitterGainDbi = 2;
  parameter Real receiverGainDbi = 2;
  parameter Real linkLossDb = 3;
  parameter Real frequency(unit="Hz") = 2.4e9;
  input Real position[3] "Aircraft position from the launch point, ENU metres";
  output Real baseStationRssi "Received power at the launch point in dBm";
protected
  Real range(unit="m") "One metre reference outside the antenna near field";
equation
  range = max(1, sqrt(position*position));
  baseStationRssi = transmitterPowerDbm + transmitterGainDbi + receiverGainDbi - linkLossDb
    - 20*log10(4*3.141592653589793*frequency*range/299792458);
end RadioLink;
