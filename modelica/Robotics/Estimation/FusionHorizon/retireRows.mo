within Robotics.Estimation.FusionHorizon;

function retireRows
  "Divide the earliest packed factor out of a packed product"
  input Real firstRow[DeltaLength] "The factor being retired";
  input Real composedRow[DeltaLength] "The product it is the left factor of";
  output Real secondRow[DeltaLength];
protected
  Robotics.Estimation.FusionHorizon.Delta first;
  Robotics.Estimation.FusionHorizon.Delta composed;
  Robotics.Estimation.FusionHorizon.Delta second;
algorithm
  // The flat-row facade over retireDelta; see composeRows for why the boundary
  // is an array and not a record.
  first := Robotics.Estimation.FusionHorizon.unpackDelta(firstRow);
  composed := Robotics.Estimation.FusionHorizon.unpackDelta(composedRow);
  second := Robotics.Estimation.FusionHorizon.retireDelta(first, composed);
  secondRow := Robotics.Estimation.FusionHorizon.packDelta(second);
end retireRows;
