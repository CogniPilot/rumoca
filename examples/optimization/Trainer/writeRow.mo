// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeRow
  input String fileName,tag;
  input Real values[:];
protected
  String line=tag;
algorithm
  for i in 1:size(values,1) loop
    line:=line+","+String(values[i],significantDigits=9);
  end for;
  Modelica.Utilities.Streams.print(line,fileName);
end writeRow;
