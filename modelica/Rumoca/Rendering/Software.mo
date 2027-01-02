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
      if parent[i] > 0 and parent[i] <= size(linkPose,1) and radius[i] > 0 then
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
    annotation(Documentation(info="<html>
<p>Give a unit direction in east, north and up axes and an origin in the same frame as the
links. The default parent array contains zeros, so no segments join the primitives. The result
is one RGB triplet.</p>
</html>"));
  end pixel;

  function image "Evaluate the camera once per frame"
    input Integer width(min=1);
    input Integer height(min=1);
    input Integer parent[:];
    input Real ray[3];
    input Real up[3];
    input Real eye[3];
    input Real linkPose[size(parent,1),7];
    input Real radius[size(parent,1)];
    input Real color[size(parent,1),3];
    input Real planeHeight;
    output Real rgb[height,width,3];
  algorithm
    for row in 1:height loop
      for col in 1:width loop
        rgb[row,col,:]:=pixel(
          eye+{0,(col-(width+1)/2)*1.9/width,0}+up*((height+1)/2-row)*1.55/height,
          ray,linkPose,radius,color,planeHeight,parent);
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>Supply width before height. A 32 by 24 image has output shape <code>[24,32,3]</code>. Keep
parent indices in the same order as the rows of link poses, using zero for roots.</p>
</html>"));
  end image;

  partial model Camera "Orthographic reference camera in world ENU coordinates"
    parameter Integer width(min=1)=40 annotation(Evaluate=true);
    parameter Integer height(min=1)=30 annotation(Evaluate=true);
    parameter Real ray[3]={-0.96,0,-0.28} "Unit viewing direction in ENU";
    parameter Real up[3]={-0.28,0,0.96} "Image up direction in ENU";
    parameter Real eye[3](each unit="m")={2.88,0,1.45} "Center of the image plane in ENU, in meters";
  end Camera;

  model Frame "Linear RGB image of one articulated entity and a ground plane"
    extends Camera;
    parameter Integer nLinks(min=1)=7 annotation(Evaluate=true);
    parameter Integer parent[nLinks](each min=0,each max=nLinks)=fill(0,nLinks)
      "One-based parent link, or zero for an unconnected sphere" annotation(Evaluate=false);
    input Real linkPose[nLinks,7] "Render.linkPose rows {east,north,up,qw,qx,qy,qz} with position in meters";
    input Real radius[nLinks](each unit="m",each min=0) "Sphere radii in meters, zero for inactive links";
    input Real color[nLinks,3] "Linear RGB albedo per link";
    input Real planeHeight(unit="m") "Ground elevation in ENU, in meters";
    output Real rgb[height,width,3] "Linear RGB, ordered top to bottom and left to right";
  equation
    rgb=image(width,height,parent,ray,up,eye,linkPose,radius,color,planeHeight);
    annotation(Documentation(info="<html>
<p>Supply a single entity’s link poses, radii and colors and the ground plane elevation.
Set <code>width</code>, <code>height</code> and <code>nLinks</code> before translation.
Set <code>parent</code> to draw a segment from a link to its parent, or leave it at zero for separate spheres.</p>
<p>The output is a linear RGB array, with three adjacent channels per pixel. See
<a href=\"modelica://Rumoca.Rendering.Examples.Frame\">Examples.Frame</a> for the same image calculation using the ECS Render system.</p>
</html>"));
  end Frame;
  annotation(Documentation(info="<html>
<p>For an orthographic image, supply one seven-component pose, radius, RGB triplet and parent
index per link. <a href=\"modelica://Rumoca.Rendering.Software.image\">image</a> returns an
array indexed by row, column and color channel. Use
<a href=\"modelica://Rumoca.Rendering.Software.pixel\">pixel</a> to inspect a single ray.</p>
</html>"));
end Software;
