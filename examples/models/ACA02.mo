// SPDX-License-Identifier: Apache-2.0
model ACA02 "Shear-flexible cantilever benchmark"
  extends Rumoca.FEA.StaticCantilever(
    length=fill(1/16,16),
    rigidity=fill(70e9 * 2.66666666667e-5,size(length,1)),
    shearCompliance=fill(1/(70e9/(2*(1+0.3)) * 0.008 * (5/6)),size(length,1)),
    tipForce=100);
  annotation(Documentation(info="<html><p>A 100 N force acts at the tip of a 1 m beam split into 16 equal elements. Compare the tip displacement with a zero shear compliance calculation to isolate shear deformation. Requires Rumoca.FEA.</p></html>"));
end ACA02;
