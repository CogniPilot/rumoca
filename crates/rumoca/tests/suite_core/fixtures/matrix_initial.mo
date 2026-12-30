model Series
  parameter Real sampleData[2,3]=[1.5,2,-3;0,11,12.25];
  output Boolean added;
  output Boolean first;
  output Boolean plain;
  output Boolean compressed;
algorithm
  when initial() then
    first := Results.store("first.mat","xx",sampleData);
    added := Results.store("first.mat","yy",sampleData,add=true);
    plain := Results.store("second.mat","zz",sampleData,version="6");
    compressed := Results.store("last.mat","other",sampleData,version="7");
  end when;
end Series;
