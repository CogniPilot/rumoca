// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeStructure "Write precisely the triangles passed to the volume mesher and the loaded spar"
  input String fileName,surfaceTag,sparTag;
  input Real x[:],tail,bend[16],flex[8],nodes[16,5];
protected
  Real faces[284,3,3];
  Integer strip,row,panel;
algorithm
  for surface in 1:3 loop
    faces:=skin(x,tail,surface,bend=bend);
    for k in 1:284 loop
      strip:=if k<=256 then 1+div(k-1,32) else if k<=270 then 1 else 8;
      row:=if k<=256 then 1+mod(div(k-1,4),8) else 1+min(7,div(mod(k-257,14)+1,2));
      // Assign the pressure jump of the containing camber panel to this skin facet.
      panel:=(if surface==1 then 0 else if surface==2 then 30 else 48)
        +3*integer((strip-0.5)*(if surface==1 then 10 else if surface==2 then 6 else 4)/8)
        +1+integer((row-0.5)*3/8);
      writeRow(fileName,surfaceTag,cat(1,{panel},faces[k,1,:],faces[k,2,:],faces[k,3,:]));
    end for;
  end for;
  writeRow(fileName,if sparTag=="spar" then "flex" else "frameFlex",flex);
  for j in 1:16 loop writeRow(fileName,sparTag,nodes[j,:]);end for;
end writeStructure;
