within RumPakStd.Worlds.Outdoor.Ocean.ShipwreckFlow;
package WreckMesh "Fluid mesh fitted to a cleaned wreck surface in local ENU metres"
  impure function writeSectionData
    input String inputFile "MAT matrix P, one row per triangle corner in ENU metres";
    input String outputFile "MAT matrices of moved points, face corners and wall tags";
    input Integer n "Number of surface triangles";
    input Integer levels(min=1) "Halvings of a base cell; the last gives the cells at the wall";
    input Real lower[3](each unit="m") "Low corner of the box";
    input Real upper[3](each unit="m") "High corner of the box";
    input Integer base[3](each min=1) "Base cells along each axis";
    output Integer cells;
  protected
    Integer shape[3]=base*integer(2^levels);
    Real p[3*n,3]=Modelica.Utilities.Streams.readRealMatrix(inputFile,"P",3*n,3,false);
    Real triangles[n,3,3];
    Integer ids[shape[1],shape[2],shape[3]],stride[shape[1],shape[2],shape[3]];
    Rumoca.Meshing.PolyMesh mesh;
    Real moved[:,3],original[:,3],volumes[:],d,maxMove=0;
    // Grid sizing is dyadic. Count only the lower corner of each fluid leaf.
    Integer movedCount=0,leafCounts[levels+1]=fill(0,levels+1),s,ratio;
    Real width[3](each unit="m")=(upper-lower)./base "Base cell edges";
  algorithm
    assert(max(width)-min(width)<=1e-9*max(width),"The base cells must be cubes: the box gives edges of "+String(width[1])+", "+String(width[2])+" and "+String(width[3])+" m");
    for f in 1:n loop
      for v in 1:3 loop triangles[f,v,:]:=p[3*(f-1)+v,:]; end for;
    end for;
    (ids,stride,cells):=Rumoca.Meshing.classifyAndRefine(lower,upper,base,levels,triangles,
      smoothSurfaceLevel=levels,captureThinSolids=true,cellsAcrossGap=5,finestWallBand=2,gradingCells=2);
    for k in 1:shape[3] loop
      for j in 1:shape[2] loop
        for i in 1:shape[1] loop
          s:=stride[i,j,k];
          if s>0 then
            if mod(i-1,s)==0 and mod(j-1,s)==0 and mod(k-1,s)==0 then
              for l in 0:levels loop
                if s==integer(2^l) then leafCounts[l+1]:=leafCounts[l+1]+1;end if;
              end for;
            end if;
          end if;
        end for;
      end for;
    end for;
    for l in 0:levels loop
      Modelica.Utilities.Streams.print(String(width[1]/2.0^(levels-l))+" m: "+String(leafCounts[l+1])+" fluid cells","sizes.txt");
    end for;
    ratio:=Rumoca.Meshing.maxAdjacentStrideRatio(stride);
    assert(ratio<=2,"Adjacent fluid cell widths must differ by at most one refinement level");
    Modelica.Utilities.Streams.print("Maximum adjacent width ratio: "+String(ratio),"sizes.txt");
    Modelica.Utilities.Streams.close("sizes.txt");
    Modelica.Utilities.Streams.print(String(cells)+" fluid leaves. Building shared faces.");
    mesh:=Rumoca.Meshing.buildTopology(ids,stride,cells,lower,upper);
    original:=mesh.points;
    Modelica.Utilities.Streams.print("Moving wall vertices.");
    moved:=Rumoca.Meshing.snapWall(mesh,triangles,lower,(upper-lower)./shape,shape,0.6);
    for i in 1:mesh.nPoints loop
      d:=sqrt((moved[i,:]-original[i,:])*(moved[i,:]-original[i,:]));
      if d>1e-9 then movedCount:=movedCount+1;maxMove:=max(maxMove,d);end if;
    end for;
    mesh.points:=moved;
    Modelica.Utilities.Streams.print("Checking signed volumes and face pyramids.");
    volumes:=Rumoca.Meshing.cellVolumes(mesh,true);
    Rumoca.Meshing.saveMesh(outputFile+".volume",mesh);
    assert(Modelica.Utilities.Streams.writeRealMatrix(outputFile,"points",moved),"Could not write moved points");
    assert(Modelica.Utilities.Streams.writeRealMatrix(outputFile+".original","points",original),"Could not write original points");
    assert(Modelica.Utilities.Streams.writeRealMatrix(outputFile+".first","first",matrix(mesh.first)),"Could not write first");
    assert(Modelica.Utilities.Streams.writeRealMatrix(outputFile+".corners","corners",matrix(mesh.corners)),"Could not write corners");
    assert(Modelica.Utilities.Streams.writeRealMatrix(outputFile+".patch","patch",matrix(mesh.patch)),"Could not write patch");
    Modelica.Utilities.Streams.print(String(cells)+" cells; "+String(movedCount)+" moved vertices; maximum displacement "+String(maxMove)+" m; minimum volume "+String(min(volumes))+" m3");
  end writeSectionData;
  annotation(Documentation(info="<html><p>One recipe serves every wreck: the box, its base grid and the number of halvings are inputs. The base cells must be cubes, so one width describes each refinement level. The Yatush mesh uses the box from {-16,-8,-1} to {16,8,7} m with 16 by 8 by 4 base cells of 2 m and five halvings, which gives 6.25 cm cells at the wall.</p></html>"));
end WreckMesh;
