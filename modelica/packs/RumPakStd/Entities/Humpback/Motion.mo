// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
package Motion "Pose the rig from the plant's absolute segment angles"
  model Articulation
    input Real torso,tail,feather,leftFin,rightFin;
    output Real bend,front,rear,fluke,port,starboard;
  equation
    bend=tail-torso;
    front=.60*bend;
    rear=.40*bend;
    fluke=feather;
    port=leftFin;
    starboard=rightFin;
  end Articulation;
end Motion;
