within Rumoca.Estimation.StrapdownINS;

function processNoiseLower "The lower triangle of one process-noise root block"
  input Real root[3, 3];
  output Real lower[3, 3];
algorithm
  lower := LinearAlgebra.LowerTriangular.unpack(3,
    LinearAlgebra.LowerTriangular.pack(root));
end processNoiseLower;
