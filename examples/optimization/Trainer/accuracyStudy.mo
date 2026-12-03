// SPDX-License-Identifier: Apache-2.0
within Trainer;
function accuracyStudy "Compare independent structural and aerodynamic discretizations at the same geometry and speed"
  input Real x[nDesign]=baseline,speed=56.59;
  output Real check[11] "60,112,180-panel power [kW]; 15,30,60-element limit tip [m]; rigid and bent fluid cell counts; cruise tip [m], coupling residual [m], changed solid/fluid voxels";
protected
  Real power,alpha,tail,panels[60,4,3],force[60,3],gamma[60],bend[16],flex[8],nodes[16,5],fine[31,5],finer[61,5];
  Integer changed=0;
  Integer rigidFluid[:,:,:],loadedFluid[:,:,:],width[:,:,:],rigidCount,loadedCount;
algorithm
  (power,alpha,tail,panels,force,gamma,bend,flex,nodes):=flexibleTrim(x,speed);
  fine:=spar(x,force,alpha,6);finer:=spar(x,force,alpha,12);
  (rigidFluid,width,rigidCount):=classifyVolume(x,tail,1,zeros(0));
  (loadedFluid,width,loadedCount):=classifyVolume(x,tail,1,bend);
  for k in 1:size(width,3) loop for j in 1:size(width,2) loop for i in 1:size(width,1) loop
    if (rigidFluid[i,j,k]>0)<>(loadedFluid[i,j,k]>0) then changed:=changed+1;end if;
  end for;end for;end for;
  check:={power,latticePower(x,speed,bend,{14,8,6},4),latticePower(x,speed,bend,{18,10,8},5),
    nodes[16,4],fine[31,4],finer[61,4],rigidCount,loadedCount,flex[1],flex[8],changed};
end accuracyStudy;
