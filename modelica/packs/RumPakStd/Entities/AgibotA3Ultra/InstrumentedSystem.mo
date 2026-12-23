// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model InstrumentedSystem "World-coupled robot with vendor-mounted sensor outputs"
  extends System;
  SensorSuite sensors(rig=rig,position=position,velocity=velocity,acceleration=acceleration,
    bodyPosition=bodyPosition,bodyRotation=bodyRotation,gravity=gravity);
end InstrumentedSystem;
