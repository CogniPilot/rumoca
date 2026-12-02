within Robotics.Estimation.FusionHorizon;

function composeRows
  "Compose two packed right factors and return a packed row"
  input Real firstRow[DeltaLength];
  input Real secondRow[DeltaLength];
  output Real composedRow[DeltaLength];
protected
  Robotics.Estimation.FusionHorizon.Delta first;
  Robotics.Estimation.FusionHorizon.Delta second;
  Robotics.Estimation.FusionHorizon.Delta composed;
algorithm
  // A FLAT-ROW FACADE over composeDelta, and it exists for the code generator
  // rather than for the algebra. A record-valued call is materialized once per
  // component of the record it returns, and a Delta has 56 of them, so every
  // Delta-returning call site in a block's algorithm multiplies the work the
  // lowering does by that factor. Measured on this block: carrying the window
  // product through Delta-valued call sites took the galec-production lowering
  // of OutputPredictor from 1.2 seconds to minutes without completing.
  //
  // Returning an ARRAY instead keeps the record inside one function body,
  // where it is evaluated once, and hands the caller a row. It is the same
  // accommodation foldBuffer and step already make, for the same defect.
  first := Robotics.Estimation.FusionHorizon.unpackDelta(firstRow);
  second := Robotics.Estimation.FusionHorizon.unpackDelta(secondRow);
  composed := Robotics.Estimation.FusionHorizon.composeDelta(first, second);
  composedRow := Robotics.Estimation.FusionHorizon.packDelta(composed);
end composeRows;
