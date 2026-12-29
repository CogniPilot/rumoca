// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
model FixedStepMethods "Explicit Runge-Kutta methods for a fixed step"
  record Method "Butcher tableau and the continuous extension of a step"
    Integer order(min=1) "Endpoint order";
    Boolean primary "Select by order when a name is omitted";
    Integer stages(min=1);
    Real c[stages] "Stage times as fractions of a step";
    Real A[stages,stages] "Strictly lower triangular stage coefficients";
    Real b[stages] "Weights for the accepted state";
    Integer endStage(min=0,max=stages) "One-based last slope for Hermite, or zero for a chord";
    Integer extensionOrder(min=1);
  end Method;

  final parameter Method Euler(
    order=1, primary=true, stages=1,
    c={0}, A=[0], b={1}, endStage=0, extensionOrder=1);

  final parameter Method Heun(
    order=2, primary=true, stages=2,
    c={0,1}, A=[0,0; 1,0], b={1/2,1/2}, endStage=2, extensionOrder=2);

  final parameter Method Midpoint(
    order=2, primary=false, stages=2,
    c={0,1/2}, A=[0,0; 1/2,0], b={0,1}, endStage=0, extensionOrder=1);

  final parameter Method Classical(
    order=4, primary=true, stages=4,
    c={0,1/2,1/2,1},
    A=[0,0,0,0; 1/2,0,0,0; 0,1/2,0,0; 0,0,1,0],
    b={1/6,1/3,1/3,1/6}, endStage=4, extensionOrder=3);
end FixedStepMethods;
