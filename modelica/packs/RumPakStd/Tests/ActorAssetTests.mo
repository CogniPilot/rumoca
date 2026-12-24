within RumPakStd.Tests;
model ActorAssetTests "Compare the MHR rest pose in NPZ with the dressed GLB and check its skin weights"
  parameter String resources=Modelica.Utilities.Files.loadResource("modelica://RumPakStd/Entities/Pedestrian/Resources");
  impure function check
    input String resources;
    output Integer count;
  protected
    String path=resources+"/Visualization/Momentum/Person.glb";
    Rumoca.Parsing.GLB.Document doc=Rumoca.Parsing.GLB.metadata(path);
    Real rest[:,3]=RumPakStd.Entities.Pedestrian.Momentum.restPositions(resources+"/Momentum/body.npz");
    Real points[:,:]=Rumoca.Parsing.GLB.readFileAccessor(path,doc,Rumoca.Parsing.GLB.attribute(doc,1,1,"POSITION"));
    Real weights[:,:]=Rumoca.Parsing.GLB.readFileAccessor(path,doc,Rumoca.Parsing.GLB.attribute(doc,1,1,"WEIGHTS_0"));
  algorithm
    count:=size(rest,1);
    assert(count==2461 and size(points,1)==count and size(points,2)==3,"Unexpected LOD4 vertex layout");
    assert(size(weights,1)==count and size(weights,2)==4,"Missing per-vertex skinning weights");
    for i in 1:count loop
      assert(max(abs(points[i,:]-rest[i,:]))<1e-6,"GLB and MHR rest positions differ in metres");
      assert(min(weights[i,:])>=0 and abs(sum(weights[i,:])-1)<1e-6,"Vertex skinning weights must sum to one");
    end for;
  end check;
  discrete Integer vertices;
algorithm
  when initial() then
    vertices:=check(resources);
  end when;
end ActorAssetTests;
