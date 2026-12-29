within Rumoca.Collision;
function skinForce "Damped compressive response on a weighted surface sample"
  input Real clearance,n[3],velocity[3],damping;
  output Real contact[5] "Force, normal load, signed clearance";
protected
  Real force[3],slip[3],load,support,normalSpeed;
algorithm
  force:=zeros(3);load:=0;
  if clearance<0 then
    normalSpeed:=(velocity)*n;slip:=velocity-normalSpeed*n;
    // Cap the overlap correction speed to dissipate an impact, including a deeply overlapping reset.
    support:=damping*min(5,-28*clearance);
    load:=max(0,support-damping*min(1,-clearance/.015)*normalSpeed-max(0,support/.55-damping)*max(0,normalSpeed));
    force:=load*(n-.48*slip/sqrt(.2^2+slip*slip));
  end if;
  contact:={force[1],force[2],force[3],load,clearance};
end skinForce;
