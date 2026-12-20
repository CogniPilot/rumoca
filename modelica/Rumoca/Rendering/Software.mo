// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Software "Reference image formation kernels"
  function pixel "Shade one orthographic ray against articulated primitives and a horizontal plane"
    input Real origin[3];
    input Real direction[3] "Unit ray direction in ENU";
    input Real linkPose[:,7] "RenderedPort link rows";
    input Real radius[size(linkPose,1)];
    input Real color[size(linkPose,1),3];
    input Real planeHeight;
    input Integer parent[size(linkPose,1)]=fill(0,size(linkPose,1)) "Parent link for the connecting segment, or zero";
    output Real rgb[3];
  protected
    constant Real light[3]={0.36,-0.48,0.8};
    Real distance;
    Real planeDistance;
    Real discriminant;
    Real projected;
    Real offset[3];
    Real normal[3];
    Real hit[3];
    Real nearest;
    Real lighting;
    Real axis[3];
    Real lateralRay[3];
    Real lateralOrigin[3];
    Real length;
    Real distanceAlong;
    Real radial;
  algorithm
    rgb:={0.20,0.34,0.48};
    nearest:=1e12;
    if direction[3] < -1e-6 then
      planeDistance:=(planeHeight-origin[3])/direction[3];
      if planeDistance > 0 then
        nearest:=planeDistance;
        hit:=origin+planeDistance*direction;
        lighting:=0.83+0.10*cos(7*hit[1])*cos(7*hit[2]);
        for i in 1:size(linkPose,1) loop
          offset:=hit-linkPose[i,1:3];
          projected:=offset*light;
          radial:=sqrt(max(0,offset*offset-projected*projected));
          if projected < 0 then
            lighting:=lighting*(1-0.22*max(0,1-radial/(1.3*radius[i]+0.001)));
          end if;
        end for;
        rgb:=lighting*{0.55,0.65,0.66};
      end if;
    end if;
    for i in 1:size(linkPose,1) loop
      offset:=origin-linkPose[i,1:3];
      projected:=offset*direction;
      discriminant:=projected*projected-offset*offset+radius[i]*radius[i];
      if radius[i] > 0 and discriminant > 0 then
        distance:=-projected-sqrt(discriminant);
        if distance > 0 and distance < nearest then
          nearest:=distance;
          normal:=(offset+distance*direction)/radius[i];
          rgb:=(0.23+0.77*max(0,normal*light))*color[i,:];
        end if;
      end if;
      if parent[i] > 0 and radius[i] > 0 then
        axis:=linkPose[parent[i],1:3]-linkPose[i,1:3];
        length:=sqrt(axis*axis);
        if length > 1e-6 then
          axis:=axis/length;
          lateralOrigin:=offset-(offset*axis)*axis;
          lateralRay:=direction-(direction*axis)*axis;
          radial:=lateralRay*lateralRay;
          projected:=lateralOrigin*lateralRay;
          discriminant:=projected*projected-radial*(lateralOrigin*lateralOrigin-(0.49*radius[i])^2);
          if radial > 1e-8 and discriminant > 0 then
            distance:=(-projected-sqrt(discriminant))/radial;
            distanceAlong:=(offset+distance*direction)*axis;
            if distance > 0 and distance < nearest and distanceAlong > 0 and distanceAlong < length then
              nearest:=distance;
              normal:=(lateralOrigin+distance*lateralRay)/(0.49*radius[i]);
              rgb:=(0.23+0.77*max(0,normal*light))*color[i,:];
            end if;
          end if;
        end if;
      end if;
    end for;
  end pixel;
end Software;
