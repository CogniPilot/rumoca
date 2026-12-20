// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SonicNetworkTests "SONIC 089 reference order and quantizer checks"
  import Network=Rumoca.Systems.Humanoid.AgibotA3Ultra.SonicNetwork;
  Real value(start=0,fixed=true);
  Real packed[640];
  Real token[64];
equation
  der(value)=1;
  packed=Network.interleaveReference({i+value for i in 1:640});
  token=Network.quantize({if i<=32 then 100 else -100 for i in 1:64});
  assert(abs(packed[59]-581-value)<1e-10,"Reference orientation starts in the wrong lane");
  assert(abs(packed[65]-59-value)<1e-10,"Second reference frame starts in the wrong lane");
  assert(abs(token[1]-15/16)<1e-10 and abs(token[64]+1)<1e-10,"Quantizer saturation does not match ONNX");
  annotation(experiment(StopTime=0.01,Interval=0.01));
end SonicNetworkTests;
