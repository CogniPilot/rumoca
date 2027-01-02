within RumPakStd.Worlds.Ocean.ShipwreckFlow;
package YatushFlow "Offline projection and short viscous startup on the surveyed, snapped fluid volume"
  impure function run
    input String meshPath,outputPath;
    input Real speed=0.22,bearing=80,nu=1.1e-6,dt=0.002;
    input Integer steps=1;
    output Real continuity;
  protected
    Rumoca.Meshing.PolyMesh mesh=Rumoca.Meshing.loadMesh(meshPath);
    Real incident[3]=speed*{sin(bearing*Modelica.Constants.pi/180),cos(bearing*Modelica.Constants.pi/180),0};
    Real patchVelocity[7,3],velocity[mesh.nCells,3],flux[mesh.nFaces],courant;
    Integer iterations;
    Integer internalCount=sum(if n>0 then 1 else 0 for n in mesh.neighbour);
    Integer wallCount=sum(if p==5 or p==7 then 1 else 0 for p in mesh.patch);
  algorithm
    for i in 1:7 loop patchVelocity[i,:]:=incident;end for;
    (velocity,flux,continuity,courant,iterations):=Rumoca.CFD.FiniteVolume.fixedBoundaryFlow(mesh.nCells,
      mesh.owner,mesh.neighbour,mesh.first,mesh.corners,mesh.points,mesh.patch,
      {false,false,false,false,true,false,true},patchVelocity,nu,incident,dt,1e-8,steps,2000,
      internalCount,wallCount,mesh.nFaces-internalCount-wallCount);
    assert(Modelica.Utilities.Streams.writeRealMatrix(outputPath,"velocity",velocity),"Could not save ENU velocity");
    Modelica.Utilities.Streams.print("Cells "+String(mesh.nCells)+", total faces "+String(mesh.nFaces)+
      ", pressure iterations "+String(iterations)+", continuity L2 "+String(continuity)+" m3/s, maximum transport CFL "+String(courant));
  end run;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.ShipwreckFlow.YatushFlow.run\">run</a> loads
the surveyed mesh and writes a matrix named <code>velocity</code> with one east,
north, up row per cell. It requires the mesh file, Modelica Standard Library file
operations and a writable output path. The mesh must use the expected patch numbering,
with patches 5 and 7 as stationary walls.</p>
<p>The default current travels at 0.22 m/s at 80 degrees clockwise from north. The
default run takes one 0.002 s step. The function returns the continuity residual in
m³/s. For initial responses to different bearings, see
<a href=\"modelica://RumPakStd.Worlds.Ocean.ShipwreckFlow.StartupResponse\">StartupResponse</a>.</p>
</html>"));
end YatushFlow;
