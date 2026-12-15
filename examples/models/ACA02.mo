// SPDX-License-Identifier: Apache-2.0
model ACA02 "Shear-flexible cantilever benchmark"
  extends Rumoca.FEA.StaticCantilever(
    length=fill(1/16,16),
    rigidity=fill(70e9 * 2.66666666667e-5,size(length,1)),
    shearCompliance=fill(1/(70e9/(2*(1+0.3)) * 0.008 * (5/6)),size(length,1)),
    tipForce=100);
end ACA02;
