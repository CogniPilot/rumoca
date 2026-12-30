within Rumoca.Collision;
function surfaceLoad "Integrate the terrain witnesses of a rigid shell in a scene without boxes"
  input Real rotation[3,3],velocity[3],spin[3],sites[:,4],surface[size(sites,1),4];
  output Real wrench[6];
protected
  Real arm[3],response[5];
algorithm
  wrench:=zeros(6);
  for i in 1:size(sites,1) loop
    if surface[i,4]<0 then
      arm:=rotation*sites[i,1:3];
      response:=skinForce(surface[i,4],surface[i,1:3],velocity+cross(spin,arm),sites[i,4]);
      wrench:=wrench+cat(1,response[1:3],cross(arm,response[1:3]));
    end if;
  end for;
  annotation(Inline=false);
end surfaceLoad;
