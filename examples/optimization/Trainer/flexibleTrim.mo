// SPDX-License-Identifier: Apache-2.0
within Trainer;
function flexibleTrim "Iterate cruise trim and spanwise bending before remeshing the fluid volume"
  input Real x[:],speed;
  output Real power,alpha,tail,panels[60,4,3],force[60,3],gamma[60],bend[16],flex[8],nodes[16,5];
protected
  Real nextBend[16],rigidPower,rigidAlpha,stress,tipRatio,residual;
algorithm
  bend:=zeros(16);
  for k in 1:12 loop
    (power,alpha,tail,panels,force,gamma):=latticePower(x,speed,bend);
    if k==1 then rigidPower:=power;rigidAlpha:=alpha;end if;
    (nodes,stress,tipRatio,nextBend):=spar(x,force,alpha);
    residual:=max(abs(nextBend-bend));
    if residual<1e-5 then
      flex:={bend[16],rigidPower,power,alpha-rigidAlpha,stress,tipRatio,k,residual};
      return;
    end if;
    bend:=nextBend;
  end for;
  assert(false,"Cruise trim and elastic wing did not converge within 0.01 mm");
end flexibleTrim;
