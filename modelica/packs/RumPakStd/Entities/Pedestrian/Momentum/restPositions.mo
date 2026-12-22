within RumPakStd.Entities.Pedestrian.Momentum;
impure function restPositions "Neutral LOD4 vertex positions in the MHR Y-up frame, in metres"
  input String path=Modelica.Utilities.Files.loadResource("modelica://RumPakStd/Entities/Pedestrian/Resources/Momentum/body.npz");
  output Real positions[:,3](each unit="m");
protected
  Real raw[:]=Rumoca.Parsing.NumPy.readReal(Rumoca.Parsing.ZIP.readMember(path,"base_shape.npy"));
algorithm
  assert(mod(size(raw,1),3)==0,"Expected XYZ vertices");
  positions:={{.01*raw[3*(i-1)+j] for j in 1:3} for i in 1:div(size(raw,1),3)};
end restPositions;
