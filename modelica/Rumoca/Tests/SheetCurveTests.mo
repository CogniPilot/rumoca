within Rumoca.Tests;
model SheetCurveTests "Continuity, weight sharing and heel of a slack sheet"
  import Rumoca.Marine.Sailing.hangingLine;
  constant Real paid=2*sinh(1);
  Real path[9,3],force[3],inclined[9,3],pull[3],vertical[9,3],load[3],taut[9,3],tight[3];
equation
  (path,force)=hangingLine({2,0,0},{0,0,1},paid,9);
  (inclined,pull)=hangingLine({2,0,0},{0,.6,.8},paid,9);
  (vertical,load)=hangingLine({0,0,1},{0,0,1},2,9);
  (taut,tight)=hangingLine({2,1,.4},{0,0,1},2,9);
  assert(max(abs(path[5,:]-{1,0,1-cosh(1)}))<1e-8,"The middle of a level catenary is its lowest point");
  assert(max(abs(force-{-1,0,-paid/2}))<1e-8,"A level end supports half the weight plus horizontal tension");
  assert(abs(path[2,3]-path[8,3])<1e-8 and path[3,3]<path[5,3]/2,
    "Arc-length samples follow a smooth curve");
  assert(abs(inclined[5,2]-.6*path[5,3])<1e-8 and abs(inclined[5,3]-.8*path[5,3])<1e-8,
    "Heel rotates the hanging line in hull axes");
  assert(abs(vertical[3,3]+.5)<1e-8 and abs(load[3]+1.5)<1e-8,"Vertical legs have no arbitrary lateral direction");
  assert(max(abs(taut[5,:]-{1,.5,.2}))<1e-8,"Axial stretch takes over for a taut span");
end SheetCurveTests;
