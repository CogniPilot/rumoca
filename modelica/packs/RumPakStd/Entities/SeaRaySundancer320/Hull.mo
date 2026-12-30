within RumPakStd.Entities.SeaRaySundancer320;
partial model Hull "Rigid geometry shared by the helm and the equipped survey cruiser"
  final parameter Real cruiserContactVertices[96,3]=Rumoca.Marine.Sailing.Shore.cruiserVertices();
  final parameter Integer cruiserContactFaces[188,3]=Rumoca.Marine.Sailing.Shore.pontoonFaces();
  final parameter Real cabinContactVertices[38,3]=Rumoca.Marine.Sailing.Shore.cruiserCabinVertices();
  final parameter Integer cabinContactFaces[46,3]=Rumoca.Marine.Sailing.Shore.cruiserCabinFaces();
  final parameter Real cruiserShellVertices[134,3]=cat(1,cruiserContactVertices,cabinContactVertices);
  final parameter Integer cruiserShellFaces[234,3]=cat(1,cruiserContactFaces,cabinContactFaces+fill(96,46,3));
  final parameter Real contactSites[368,4]=contactQuadrature(cruiserShellVertices,cruiserShellFaces);

  function contactQuadrature "Unique triangle vertices and centroids with summed tributary damping"
    input Real vertices[:,3];
    input Integer faces[:,3];
    output Real sites[size(vertices,1)+size(faces,1),4];
  protected
    Real a[3],b[3],c[3],area[3],weight;
    Integer centroid;
  algorithm
    sites:=zeros(size(vertices,1)+size(faces,1),4);
    sites[1:size(vertices,1),1:3]:=vertices;
    for face in 1:size(faces,1) loop
      a:=vertices[faces[face,1],:];b:=vertices[faces[face,2],:];c:=vertices[faces[face,3],:];
      area:=cross(b-a,c-a);weight:=75*sqrt(area*area);
      centroid:=size(vertices,1)+face;
      sites[centroid,:]:=cat(1,(a+b+c)/3,{weight});
      // All terms in skinContact's force law scale linearly with damping.
      for corner in 1:3 loop
        sites[faces[face,corner],4]:=sites[faces[face,corner],4]+weight;
      end for;
    end for;
  end contactQuadrature;
end Hull;
