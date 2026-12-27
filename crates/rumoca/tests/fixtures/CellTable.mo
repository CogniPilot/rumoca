model CellTable
  import Data = Modelica.Electrical.Batteries.ParameterRecords.TransientData;
  model Component
    parameter Modelica.Electrical.Batteries.ParameterRecords.TransientData.CellData cellData;
    Modelica.Blocks.Tables.CombiTable1Ds lookup(
      table=cellData.OCV_SOC_internal,
      smoothness=cellData.smoothness,
      extrapolation=Modelica.Blocks.Types.Extrapolation.HoldLastPoint);
    output Real fraction = lookup.y[1];
  equation
    lookup.u = 0.1 + time;
  end Component;
  model Group
    parameter Modelica.Electrical.Batteries.ParameterRecords.TransientData.StackData stackData;
    Component cells[stackData.Ns, stackData.Np](cellData=stackData.cellData);
  end Group;
  parameter Data.ExampleData cell(Qnom=18000, Ri=0.0035);
  parameter Data.StackData stack(Ns=2, Np=1, kDegraded=[1,1],
    cellDataOriginal=cell, cellDataDegraded=cell);
  Group group(stackData=stack);
  Component direct[stack.Ns, stack.Np](cellData=stack.cellData);
  output Real fraction = group.cells[1,1].fraction;
end CellTable;
