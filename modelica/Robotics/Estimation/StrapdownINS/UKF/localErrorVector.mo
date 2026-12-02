within Robotics.Estimation.StrapdownINS.UKF;

function localErrorVector
  "Body-local tangent carrying one flattened nominal state to another"
  input NominalVector reference;
  input NominalVector target;
  output TangentVector error;
protected
  Real groupError[10];
algorithm
  groupError := Robotics.LieGroups.SE23.Quat.product(
    Robotics.LieGroups.SE23.Quat.inverse(reference[1:10]), target[1:10]);
  error := cat(1, Robotics.LieGroups.SE23.Quat.log_map(groupError),
    target[11:13] - reference[11:13],
    target[14:16] - reference[14:16]);
end localErrorVector;
