// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Rdd2;
package Airframe "Nominal mass, propulsion and dimensions in body FLU relative to the centre of mass"
  constant Real mass = 2.0;
  constant Real gravity = 9.80665;
  constant Real thrustCoefficient = 8.54858e-6;
  constant Real maximumSpeed = 1100;
  constant Real armedIdleSpeed(unit="rad/s") = 1000*2*Modelica.Constants.pi/60
    "Armed ESC idle of 1000 rpm, about 1.9 percent of hover thrust";
  constant Real inertia[3] = {0.02166666666666667, 0.02166666666666667, 0.04000000000000001};
  constant Real parkedAngles[4] = {0.25,0.85,-0.43,0.61};
  constant Real hubHeight = 0.060;
  constant Real bladeRadius = 0.146385;
  constant Real skidHalfLength = 0.125;
  constant Real skidOffset = 0.1323;
  constant Real skidReference[2] = {0.008,1} "Stiff skid feet on a solid surface";
  constant Real skidImpedance[5] = {0.98,0.99,0.000002,0.5,2};
  constant Real skidRadius = 0.010;
  constant Real skidDrop = 0.2176 + skidRadius;
  constant Integer probeCount=13 "Four feet, fuselage, four hubs and four outer blade tips";
  constant Real radii[probeCount]=cat(1,fill(skidRadius,4),{.076},fill(.021,4),fill(.013,4));

  function probes "Sphere centres in FLU for the shared surface contact system"
    input Real hubs[4,3];
    output Real centres[probeCount,3];
  protected
    Real radial[3];
  algorithm
    centres[1:4,:]:=Rumoca.RigidBody.Flight.Quadrotor.legOffsets(
      skidHalfLength-skidRadius,skidOffset,skidRadius-skidDrop);
    centres[5,:]:={0,0,.026};
    centres[6:9,:]:=hubs;
    for i in 1:4 loop
      radial:={hubs[i,1],hubs[i,2],0};
      centres[9+i,:]:=hubs[i,:]+(bladeRadius-radii[9+i])*radial/sqrt(radial*radial);
    end for;
  end probes;

  constant Integer partCount = 20;

  function contactParts "Convex contact envelopes for the airframe, skids and payload"
    import box = Rumoca.Collision.ConvexPolytope.boxVertices;
    input Real hubs[4,3];
    input Real radius;
    output Real vertices[partCount,8,3];
  protected
    Real sx,sy,t,side,level;
    constant Real eye[3,3]=identity(3);
  algorithm
    vertices[1,:,:]:=box({0,0,.026},eye,{.076,.076,.031});
    for k in 1:4 loop
      sx:=sign(hubs[k,1]);
      sy:=sign(hubs[k,2]);
      // Each skid has independent front and rear deck contacts.
      vertices[5+k,:,:]:=box({skidHalfLength/2*sx,skidOffset*sy,skidRadius-skidDrop},eye,
        {skidHalfLength/2,skidRadius,skidRadius});
      vertices[9+k,:,:]:=box(hubs[k,:]-{0,0,.003},eye,{radius,radius,.013});
      for i in 1:8 loop
        t:=mod(i-1,2);
        side:=2*mod(div(i-1,2),2)-1;
        level:=div(i-1,4);
        vertices[1+k,i,:]:={
          .037*sx*(1-t)+hubs[k,1]*t-sy*side*(.008+.013*t),
          .037*sy*(1-t)+hubs[k,2]*t+sx*side*(.008+.013*t),
          .004+.016*level+t*(-.006+.025*level)};
      end for;
    end for;
    for k in 1:2 loop
      sy:=2*k-3;
      for i in 1:8 loop
        level:=div(i-1,4);
        vertices[13+k,i,:]:={.018*(2*mod(i-1,2)-1),
          sy*(skidOffset*(1-level)+.056*level)+.014*(2*mod(div(i-1,2),2)-1),
          (skidRadius-skidDrop)*(1-level)};
      end for;
    end for;
    vertices[16,:,:]:=box({.122,0,.004},eye,{.042,.040,.030});
    vertices[17,:,:]:=box({0,0,-.023},eye,{.061,.023,.024});
    vertices[18,:,:]:=box({-.052,.021,.076},eye,{.003,.003,.048});
    vertices[19,:,:]:=box({-.052,.021,.126},eye,{.022,.022,.005});
    vertices[20,:,:]:=box({-.052,-.039,.068},eye,{.003,.003,.036});
  end contactParts;
end Airframe;
