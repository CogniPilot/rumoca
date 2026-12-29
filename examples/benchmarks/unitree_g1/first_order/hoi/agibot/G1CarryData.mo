// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

package G1CarryData "A3 Ultra P1 in the shared 2 kg box task"
  import Rig = HingeRig;
  extends CarryPayload;
  constant Real neutral[29]=Rig.neutral;
  extends G1Tiles.TreeData(
    affineDrive=true,meanInertia=(Rig.massTrace+3*payload+principal[1]+principal[2]+principal[3])/41,iterations=5,
    freeBodies={{payload,center[1],center[2],center[3],principal[1],principal[2],principal[3],
      orientation[1],orientation[2],orientation[3],orientation[4]}},
    bodyInvWeight=Rig.bodyInvWeight,hingeInvWeight=Rig.hingeInvWeight,
    controlRange=Rig.controlRange,armature=Rig.armature,kp=Rig.kp,kd=Rig.kd,
    geomOrientation=Rig.geomOrientation,geomHalfLength=Rig.geomHalfLength);
end G1CarryData;
