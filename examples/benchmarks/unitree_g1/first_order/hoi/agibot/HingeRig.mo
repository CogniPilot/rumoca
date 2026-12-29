// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

package HingeRig "A3 Ultra P1 with fixed hand and neck articulation"
  import Layout = RumPakStd.Entities.UnitreeG1.Data;
  import Gains = RumPakStd.Entities.AgibotA3Ultra.SonicActuators;
  extends A3CarryPlant;
  // The importer checks this ordering before the fixed-size adjoint can be used.
  constant Integer parent[30]=Layout.parent;
  constant Integer body[33]=Layout.body;
  constant Integer pair[502,2]=Layout.pair;
  constant Integer contactDimension[502]=Layout.contactDimension;
  constant Real solref[2]=Layout.solref;
  constant Real solimp[5]=Layout.solimp;
  constant Real gravity[3]={0,0,-9.81};
  constant Real stepSize=Gains.physicsStep;
  constant Real home[36]=cat(1,{0.0,0.0,1.08,1.0,0.0,0.0,0.0},neutral);
  constant Real meanInertia=massTrace/35;
  // SONIC stores waist, arms, legs. The carry policy stores legs, waist, arms.
  constant Real kp[29]=cat(1,Gains.stiffness[18:29],Gains.stiffness[1:17]);
  constant Real kd[29]=cat(1,Gains.damping[18:29],Gains.damping[1:17]);
  constant Real controlRange[29,2]=jointRange;
end HingeRig;
