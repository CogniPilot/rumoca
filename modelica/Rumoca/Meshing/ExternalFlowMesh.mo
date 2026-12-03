within Rumoca.Meshing;
model ExternalFlowMesh "Generate an OpenFOAM case mesh during initialization"
  parameter String surfacePath "Path to a closed triangulated ASCII STL";
  parameter String meshDirectory="" "Optional export to a new or empty constant/polyMesh directory";
  parameter Real lower[3](each unit="m"),upper[3](each unit="m");
  parameter Integer baseCells[3],levels(min=0)=1;
  parameter Real metresPerUnit=1,snapFraction(min=0,max=0.6)=0.2;
  parameter Integer layers(min=0)=0;
  parameter Real layerThickness(unit="m")=0,growth(min=1)=1.2;
  parameter Real refinementBoxes[:,2,3](each unit="m")=fill(0.0,0,2,3)
    "Optional axis-aligned refinement regions as pairs of lower and upper corners";
  parameter Integer boxLevels[size(refinementBoxes,1)]=fill(levels,size(refinementBoxes,1))
    "Target refinement level inside each region";
  parameter Integer smoothSurfaceLevel(min=0)=levels "Refinement on faces away from sharp edges";
  parameter Real featureAngle(unit="rad")=Modelica.Constants.pi/4 "Dihedral threshold for finest surface refinement";
  parameter Boolean captureThinSolids=false "Capture intersected cells where adjacent centres miss the solid";
  parameter Integer expectedBodyComponents(min=0)=0 "Expected number of wall shells; zero skips this check";
  parameter Method method=if captureThinSolids then Method.thinWallCartesian else Method.snappedCartesian;
  parameter String cacheDirectory="" "Set to reuse a stored volume mesh";
  parameter Integer cellsAcrossGap(min=0)=4 "Desired cells across resolved fluid gaps";
  parameter Integer finestWallBand(min=0)=2 "Padding around each finest-level surface facet, in finest cell widths";
  parameter Integer gradingCells(min=0)=0 "Intermediate cell widths between refinement levels; zero disables extra grading";
  final parameter Integer cells(fixed=false);
initial algorithm
  cells:=meshSTL(surfacePath,meshDirectory,lower,upper,baseCells,levels,metresPerUnit,
    snapFraction,layers,layerThickness,growth,refinementBoxes,boxLevels,smoothSurfaceLevel,featureAngle,captureThinSolids,expectedBodyComponents,method,cacheDirectory,cellsAcrossGap,finestWallBand,gradingCells);
end ExternalFlowMesh;
