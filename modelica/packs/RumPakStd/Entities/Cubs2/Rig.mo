within RumPakStd.Entities.Cubs2;
package Rig "Sport Cub S 2 visual and landing gear datums in body FLU"
  constant Real span(unit="m")=0.617;
  constant Real length(unit="m")=0.4145;
  constant Real nose(unit="m")=0.118 "Forward end of spinner";
  constant Integer linkCount=8;
  constant Real tyreRadius[3](each unit="m")={0.016,0.016,0.0064};
  constant Real pivots[linkCount,3](each unit="m")=[
     -0.041, 0.124,0.035;
     -0.041,-0.124,0.035;
     -0.254,     0,0.002;
     -0.254,     0,0.005;
      0.105,     0,    0;
      0.031, 0.058,-0.0645;
      0.031,-0.058,-0.0645;
     -0.266,     0,-0.0305]
    "Left and right ailerons, elevator, rudder, propeller, left and right main wheels, tailwheel";
  constant Real axes[linkCount,3]=[
    0,1,0.038;
    0,1,-0.038;
    0,1,0;
    0,0,1;
    1,0,0;
    0,1,0;
    0,1,0;
    0,1,0] "Aileron hinge axes follow the dihedral";
  constant Integer probeCount=11;
  constant Real probeCentres[probeCount,3](each unit="m")=cat(1,pivots[6:8,:],
    [ 0.102,0,0;
      0,0,0.004;
     -0.016, 0.298,0.043;
     -0.016,-0.298,0.043;
     -0.016, 0.152,0.037;
     -0.016,-0.152,0.037;
     -0.258,0,0.057;
     -0.282,0,0.005])
    "Wheels, nose, cabin, wingtips, midspan, fin and tail";
  constant Real probeRadii[probeCount](each unit="m")=cat(1,tyreRadius,
    {0.016,0.030,0.011,0.011,0.011,0.011,0.011,0.0145});
  constant Real boundsRadius(unit="m")=0.320 "Enclose every probe about the centre of gravity";
  constant Real minCorner[3](each unit="m")={nose-length,-span/2,pivots[6,3]-tyreRadius[1]};
  constant Real maxCorner[3](each unit="m")={nose,span/2,0.069};
end Rig;
