// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
package CartonGeometry "Hand contacts on open panels and a solid envelope for scenery"
  constant Real axes[3,3]=[1,0,0;0,1,0;0,0,1];
  constant Integer slices=8 "Angular subdivisions of a quarter of a grip end";
  constant Integer panels=8+8*slices;
  constant Integer count=panels+1;
  constant Rumoca.Collision.ShapeKind kind[count]=fill(Rumoca.Collision.ShapeKind.Box,count);
  constant Integer group[count]=cat(1,fill(2,panels),{3});
  constant Boolean mask[4,4]=[false,false,true,true;
    false,false,false,true;true,false,false,false;true,true,false,false]
    "Scenery, shell panels, envelope, hand capsules";

  function shapes "Local position and half extents of each primitive, in metres"
    input Real dimensions[3];
    output Real rows[count,6];
  protected
    Real x,y,z,t,a,b,h,w,lo,hi,u;
    Integer k;
  algorithm
    x:=dimensions[1]/2;
    y:=dimensions[2]/2;
    z:=dimensions[3]/2;
    t:=Layout.handhold[4];
    b:=Layout.handhold[2]/2;
    a:=Layout.handhold[1]/2-b;
    h:=z-Layout.handhold[3];
    assert(t>0 and b>0 and a>=0 and x-t>a+b and y>t and abs(h)+b<z-t,
      "The carton must have room for the open grips between the top and bottom flaps");
    rows:=zeros(count,6);
    k:=0;
    for side in -1:2:1 loop
      rows[k+1,:]:={0,0,side*(z-t/2),x,y,t/2};
      rows[k+2,:]:={side*(x-t/2),0,0,t/2,y,z-t};
      w:=side*(y-t/2);
      lo:=h-b;
      hi:=h+b;
      rows[k+3,:]:={0,w,(lo-z+t)/2,x-t,t/2,(lo+z-t)/2};
      rows[k+4,:]:={0,w,(hi+z-t)/2,x-t,t/2,(z-t-hi)/2};
      k:=k+4;
      // Partition each end face without overlapping solids. At the middle
      // of each strip the aperture follows the circular edge of the die cut.
      for j in 1:slices loop
        lo:=b*sin((j-1)*Modelica.Constants.pi/(2*slices));
        hi:=b*sin(j*Modelica.Constants.pi/(2*slices));
        u:=a+b*cos((j-.5)*Modelica.Constants.pi/(2*slices));
        for vertical in -1:2:1 loop
          for horizontal in -1:2:1 loop
            k:=k+1;
            rows[k,:]:={horizontal*(x-t+u)/2,w,h+vertical*(lo+hi)/2,
              (x-t-u)/2,t/2,(hi-lo)/2};
          end for;
        end for;
      end for;
    end for;
    // Only scenery sees the envelope. The open panels alone contact fingers.
    rows[count,:]:={0,0,0,x,y,z};
  end shapes;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.MovingCompany.CartonGeometry.shapes\">shapes</a>
takes full outer dimensions and returns local centres and half extents in metres. The
first 72 boxes form panels around open handholds. The last box encloses the whole
carton.</p>
<p>Use the supplied collision groups and mask to keep hand contact on the panels and
scenery contact on the enclosing box. Testing fingers against the enclosing box would
close the handholds.</p>
</html>"));
end CartonGeometry;
