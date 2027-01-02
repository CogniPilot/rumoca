// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package GeographicView "WGS84 navigation, view-frame transformations and local terrain support"
  constant Real pi=atan2(0,-1);
  constant Real radius=Rumoca.Geodesy.Wgs84A_m;
  constant Real polar=1-Rumoca.Geodesy.Wgs84Flattening;

  model Site "Site degrees and angular drag offsets to geodetic frame angles"
    input Real latitudeDeg,longitudeDeg,north,east,dragged;
    output Real latitude,longitude;
  protected
    Real angle;
  equation
    angle=latitudeDeg*pi/180+north;
    latitude=noEvent(if dragged>0 then min(1.57,max(-1.57,angle)) else angle);
    longitude=longitudeDeg*pi/180+east;
  end Site;

  model Axis "One direction cosine row for forward or transposed ENU/ECEF rotation"
    input Real a,b,c,x,y,z;
    output Real component;
  equation
    component=a*x+b*y+c*z;
  end Axis;

  model Displacement "Difference between normalized ellipsoid origins, in ECEF metres"
    input Real ox,oy,oz,tx,ty,tz;
    output Real x,y,z;
  equation
    x=(tx-ox)*radius;
    y=(ty-oy)*radius;
    z=(tz-oz)*radius;
  end Displacement;

  model Marker "Show a facing geographic site inside the usable planet viewport"
    input Real viewX,viewY,viewZ,horizontal,vertical;
    input Real eyeE,eyeN,eyeU,siteE,siteN,siteU,normalE,normalN,normalU;
    output Real shown,left,top;
  protected
    Axis sight(a=normalE,b=normalN,c=normalU,x=eyeE-siteE,y=eyeN-siteN,z=eyeU-siteU);
    Real px,py,depth;
  equation
    depth=noEvent(if viewZ<0 then -viewZ else 1);
    px=viewX/(depth*horizontal);
    py=viewY/(depth*vertical);
    shown=noEvent(if viewZ<0 and abs(px)<0.98 and abs(py)<0.98 and sight.component>0 then 1 else 0);
    left=(px+1)*50;
    top=(1-py)*50;
  end Marker;

  model PickRay "Express the displayed WGS84 ellipsoid as a unit sphere for pointer hits"
    input Real x,y,z,dx,dy,dz;
    output Real ox,oy,oz,ux,uy,uz,center,radiusSquared;
  protected
    Real norm;
  equation
    ox=x;
    oy=y;
    oz=z/polar;
    norm=sqrt(max(1e-24,dx^2+dy^2+(dz/polar)^2));
    ux=dx/norm;
    uy=dy/norm;
    uz=dz/polar/norm;
    center=-(ox*ux+oy*uy+oz*uz);
    radiusSquared=ox^2+oy^2+oz^2;
  end PickRay;

  model Arc "Shortest rotation carrying an anchored normal toward a destination on the globe"
    input Real ax,ay,az,bx,by,bz,fraction;
    output Real qx,qy,qz,qw,moved,complete;
  protected
    Real dotPlusOne,opposite,x,y,z,norm,angle,gain;
  equation
    dotPlusOne=1+(ax*bx+ay*by+az*bz);
    opposite=noEvent(if dotPlusOne<2.220446049250313e-16 then 1 else 0);
    x=noEvent(if opposite>0 then (if abs(ax)>abs(az) then -ay else 0) else ay*bz-az*by);
    y=noEvent(if opposite>0 then (if abs(ax)>abs(az) then ax else -az) else az*bx-ax*bz);
    z=noEvent(if opposite>0 then (if abs(ax)>abs(az) then 0 else ay) else ax*by-ay*bx);
    norm=sqrt(x^2+y^2+z^2);
    angle=atan2(norm,max(0,dotPlusOne)*(1-opposite))*fraction;
    gain=sin(angle)/max(norm,1e-30);
    qx=x*gain;
    qy=y*gain;
    qz=z*gain;
    qw=cos(angle);
    moved=noEvent(if (ax-bx)^2+(ay-by)^2+(az-bz)^2>=1e-18 then 1 else 0);
    complete=noEvent(if fraction>=1 then 1 else 0);
  end Arc;

  model Support "Support the lowest deformed vertex and retain its offset after the final rotation"
    input Real pivot,bottom,ground,settled,cached,offset;
    output Real contact,height,placed,retain,probe;
  equation
    retain=noEvent(if settled>0 or cached>0 then 1 else 0);
    contact=noEvent(if retain>0 or bottom<=ground then 1 else 0);
    height=noEvent(if cached>0 then offset else pivot-bottom);
    placed=ground+height;
    probe=pivot+500;
  end Support;
  model Ground "Ground altitude from live height above terrain or the site's water datum"
    input Real origin,clearance,measured,datum;
    output Real altitude;
  equation
    altitude=noEvent(if measured>0 then origin-clearance else datum);
  end Ground;
  annotation(Documentation(info="<html>
<p><code>Site</code> converts the input latitude and longitude from degrees to radians before
adding drag offsets. Pass those offsets in radians to avoid applying the conversion twice.</p>
</html>"));
end GeographicView;
