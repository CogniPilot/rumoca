// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Hobie16;
package Inspection "Measurements in hull axes, drawn at the same stations as the sailing plant"
  function lineOfAction "Nearest point on the resultant force line to the sail centre"
    input Real force[3],moment[3],centre[3];
    output Real point[3];
  protected
    Real residual[3];
  algorithm
    residual:=moment-cross(centre,force);
    point:=if force*force>1e-4 then centre+cross(force,residual)/(force*force) else centre;
  end lineOfAction;

  function arc "Signed sheet moment about the luff, right-hand positive"
    input Real origin[3],axis[3],torque;
    output Real points[13,3];
  protected
    Real radial[3],tangent[3],angle,extent,radius;
  algorithm
    radial:=Rig.unit(cross(axis,{0,1,0}),{-1,0,0});
    tangent:=cross(axis,radial);
    extent:=sign(torque)*min(5.25,log(1+abs(torque)/6));
    radius:=.29+.12*min(1,abs(torque)/80);
    for j in 1:13 loop
      angle:=extent*(j-1)/12;
      points[j,:]:=origin+.22*axis+radius*(cos(angle)*radial+sin(angle)*tangent);
    end for;
  end arc;

  function sheetMoments "One signed arc per sail"
    input Real tacks[2,3],axisX[2],axisZ[2],torques[2];
    output Real points[2,13,3];
  algorithm
    for i in 1:2 loop
      points[i,:,:]:=arc(tacks[i,:],{axisX[i],0,axisZ[i]},torques[i]);
    end for;
  end sheetMoments;

  function waterline "Align each interpolated sample with the current horizontal probe position"
    input Real x[12],spacing,z,up[3],water[2,12];
    output Real points[2,12,3];
  protected
    Real foot[3];
  algorithm
    for h in 1:2 loop
      for j in 1:12 loop
        foot:={x[j],(3-2*h)*spacing,0};
        points[h,j,:]:=foot+(water[h,j]-z-up*foot)*up;
      end for;
    end for;
  end waterline;

  function pressure "Signed normal pressure at the centre of each four-corner panel"
    input Real vertices[64,3],jump[42];
    output Real paths[42,2,3];
  protected
    Integer left;
    Real normal[3],centre[3],diagonal[3],other[3];
  algorithm
    for i in 1:42 loop
      left:=1+4*div(i-1,3)+mod(i-1,3)+(if i>27 then 4 else 0);
      centre:=.25*(vertices[left,:]+vertices[left+1,:]+vertices[left+4,:]+vertices[left+5,:]);
      diagonal:=vertices[left+5,:]-vertices[left,:];
      other:=vertices[left+4,:]-vertices[left+1,:];
      normal:=Rig.unit(cross(diagonal,other),zeros(3));
      paths[i,1,:]:=centre;
      paths[i,2,:]:=centre+.52*tanh(jump[i]/20)*normal;
    end for;
  end pressure;
  annotation(Documentation(info="<html>
<p>Pass force, moment and sail centre in consistent hull axes to <code>lineOfAction</code>.
For a squared force magnitude at or below 0.0001 the line is poorly defined and the function
returns the sail centre.</p>
</html>"));
end Inspection;
