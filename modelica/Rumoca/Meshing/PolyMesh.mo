within Rumoca.Meshing;
record PolyMesh "Indexed polyhedral cells with oriented faces and named boundary groups"
  Integer nPoints;
  Integer nFaces;
  Integer nCorners;
  Integer nCells;
  Real points[:,3](each unit="m");
  Integer first[:] "Face f uses corners[first[f]:first[f+1]-1]";
  Integer corners[:];
  Integer owner[:];
  Integer neighbour[:] "Zero on a boundary";
  Integer patch[:] "Zero internal. Generated Cartesian meshes use 1/2 x min/max, 3/4 y, 5/6 z and 7 body";
  annotation(Documentation(info="<html>
<p>Face <code>f</code> uses the point indices from
<code>corners[first[f]:first[f+1]-1]</code>. The extra entry in <code>first</code>
closes the last range. A zero neighbour marks a boundary, while a zero patch marks an
internal face. Internal face normals point from owner to neighbour.</p>
</html>"));
end PolyMesh;
