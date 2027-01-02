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
  annotation(Documentation(info="<html>
<p>Pass absolute torso and tail angles in the same units. <code>Articulation</code> splits
their difference between the front and rear joints in a 60 to 40 ratio. Equal input angles
produce zero bend.</p>
</html>"));
end Motion;
