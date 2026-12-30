within RumPakStd.Entities.Piccard;
package PiccardSolids "Pressure housing, ducts and frame plates in forward, port and up metres"
  constant Integer count=13;
  constant Real reach=0.359 "Enclosing radius rounded up to millimetres";
  constant Real dome[4]={0.27,0,0.05,0.084};
  constant Real ductRadius=.053,ductHalf=.02375,ductOffset=.00025;
  constant Real primitives[count,7]=[
    0,0,0.05,0.271,0.0915,0.0915,1;
    0.18025,0.16,0,ductHalf,ductRadius,ductRadius,1;
    0.18025,-0.16,0,ductHalf,ductRadius,ductRadius,1;
    0.0325,0.16,ductOffset,ductRadius,ductRadius,ductHalf,3;
    0.0325,-0.16,ductOffset,ductRadius,ductRadius,ductHalf,3;
    -0.215,0.16,ductOffset,ductRadius,ductRadius,ductHalf,3;
    -0.215,-0.16,ductOffset,ductRadius,ductRadius,ductHalf,3;
    0,-0.109,-0.011875,0.30125,0.00475,0.067125,0;
    0,0.109,-0.011875,0.30125,0.00475,0.067125,0;
    -0.01,0,-0.0845,0.2475,0.1,0.00325,0;
    -0.265,0,-0.0885,0.008,0.11125,0.00475,0;
    0.215,0,-0.0885,0.008,0.11125,0.00475,0;
    0,0,0.1475,0.05,0.034,0.0025,0] "Body centre, axis-aligned half dimensions, cylinder axis (1..3) or 0 for plate";

  model Survey "Nominal contacts, assembly scale and pressure window"
    output Real shapes[count,7]=primitives;
    output Real window[4]=dome;
    output Real scale=.5;
    output Integer ducts=6;
  end Survey;

  model Duct "Collision view for a vehicle with measured thruster mounts"
    input Real mountX,mountY,mountZ,axisZ;
    output Real x,y,z,hx,hy,hz,axis;
  equation
    axis=noEvent(if axisZ>=1 then 3 else 1);
    x=mountX+noEvent(if axis<2 then ductOffset else 0);
    y=mountY;
    z=mountZ+noEvent(if axis>2 then ductOffset else 0);
    hx=noEvent(if axis<2 then ductHalf else ductRadius);
    hy=ductRadius;
    hz=noEvent(if axis>2 then ductHalf else ductRadius);
  end Duct;
end PiccardSolids;
