// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
model ProbeOperators
  input Real probe[9]={0,0,.015,0,0,0,1e5,12,.8},panel[6]={0,0,.062,.195,.0025,.041};
  input Real radius=.012;
  input Real state[2]=zeros(2),drive[3]={0,0,10},dimensions[3]={.021,.007,.0005};
  output Real nextState[3];
  output Real load[4],foot[4];
equation
  nextState=PanelContact.transfer(state,drive,dimensions);
  foot=PanelContact.support(probe,panel,radius);
  load=PanelContact.finger(probe,panel);
end ProbeOperators;
