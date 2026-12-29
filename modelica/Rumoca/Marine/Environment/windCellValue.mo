within Rumoca.Marine.Environment;
function windCellValue "Bilinear interpolation of one wind component within a cell"
  input Real sw,se,nw,ne;
  input Real eastFraction,northFraction;
  output Real value;
algorithm
  value:=(1-northFraction)*((1-eastFraction)*sw+eastFraction*se)
        +northFraction*((1-eastFraction)*nw+eastFraction*ne);
end windCellValue;