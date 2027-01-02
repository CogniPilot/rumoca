// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package PathView "Present body-local knot samples and fittings from a committed frame"
  constant Real tolerance=1e-6;

  model Section "Cross section of a line or a flat ribbon at its nominal radius"
    input Real radius,ribbon;
    output Real halfWidth,halfDepth,sides,roughness;
  equation
    halfWidth=radius;
    halfDepth=radius*noEvent(if ribbon>0 then .18 else 1);
    sides=7;
    roughness=.92;
  end Section;

  model Segment "Center and shortest rotation from body up to the next knot"
    input Real ax,ay,az,bx,by,bz;
    output Real cx,cy,cz,qw,qx,qy,span,visible;
  protected
    Real dx,dy,dz,horizontalSquared,weight,norm,inverse;
  equation
    dx=bx-ax;
    dy=by-ay;
    dz=bz-az;
    horizontalSquared=dx^2+dy^2;
    span=sqrt(horizontalSquared+dz^2);
    visible=noEvent(if span>tolerance then 1 else 0);
    cx=(ax+bx)/2;
    cy=(ay+by)/2;
    cz=(az+bz)/2;
    weight=noEvent(if dz<0 then horizontalSquared/max(tolerance,span-dz) else span+dz)
      "Rationalize span + dz for near-vertical downward lines";
    norm=sqrt(horizontalSquared+weight^2);
    inverse=visible/noEvent(if norm>0 then norm else 1);
    qw=noEvent(if visible>0 then weight*inverse else 1);
    qx=-dy*inverse;
    qy=noEvent(if visible>0 and norm<=0 then -1 else dx*inverse)
      "A half turn about the lateral axis for an exactly downward segment";
  end Segment;

  model Axes "Right-handed fitting in parent space. Collinear directions preserve the prior attitude"
    input Real ax,ay,az,bx,by,bz "Unit directions of the first axis and the in-plane guide";
    output Real yx,yy,yz,zx,zy,zz,valid;
  protected
    Real nx,ny,nz,length,scale;
  equation
    nx=ay*bz-az*by;
    ny=az*bx-ax*bz;
    nz=ax*by-ay*bx;
    length=sqrt(nx^2+ny^2+nz^2);
    valid=noEvent(if length>tolerance then 1 else 0);
    scale=valid/max(length,tolerance);
    zx=nx*scale;
    zy=ny*scale;
    zz=nz*scale;
    yx=zy*az-zz*ay;
    yy=zz*ax-zx*az;
    yz=zx*ay-zy*ax;
  end Axes;

  model Pin "Gate a group of attachments and retain orientation when no normal is available"
    input Real command,normSquared;
    output Real visible,orient;
  equation
    visible=noEvent(if command>0 then 1 else 0);
    orient=noEvent(if normSquared>tolerance^2 then 1 else 0);
  end Pin;
  annotation(Documentation(info="<html>
<p>Use the knot positions from one committed frame. At a given radius, <code>Section</code>
keeps the half width fixed and reduces the half depth to 18 percent for a flat ribbon.</p>
</html>"));
end PathView;
