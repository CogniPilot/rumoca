// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SurveyInstrument "Mast survey cameras and the imaging sonar"
  model MastCalibration "The same forward, port, up calibration as the exported exposure"
    input Real camera;
    output Real azimuthRad,fovDegrees;
  equation
    azimuthRad=camera*3.141592653589793/2;
    fovDegrees=200;
  end MastCalibration;

  model MastLens "Equidistant lens ray for an individual port or its cell in the atlas"
    input Real u,v,mode,selected;
    output Real forward,port,up,index;
  protected
    Real column,row,i,x,y,r,limit,scale,c,s;
    MastCalibration lens(camera=i);
  equation
    column=noEvent(floor(u*2));
    row=noEvent(floor(v*2));
    i=noEvent(if mode>1 then selected else column+2*row);
    x=noEvent(if mode>1 then u*2-1 else (2*u-column)*2-1);
    y=noEvent(if mode>1 then v*2-1 else (2*v-row)*2-1);
    r=sqrt(x*x+y*y);
    limit=lens.fovDegrees*3.141592653589793/360;
    scale=sin(r*limit)/max(r,.00001);
    c=cos(lens.azimuthRad);
    s=sin(lens.azimuthRad);
    forward=cos(r*limit)*c+scale*x*s;
    port=cos(r*limit)*s-scale*x*c;
    up=scale*y;
    index=noEvent(if r>1 then -1 else i);
  end MastLens;

  model PanoramaRay "Body ray addressed by an equirectangular pixel"
    input Real u,v;
    output Real forward,port,up;
  protected
    Real azimuth,altitude;
  equation
    azimuth=(.5-u)*2*3.141592653589793;
    altitude=(v-.5)*3.141592653589793;
    forward=cos(azimuth)*cos(altitude);
    port=sin(azimuth)*cos(altitude);
    up=sin(altitude);
  end PanoramaRay;

  model MastRay "Address the world cubes for an exposure or the body-frame atlas for a panorama"
    input Real u,v,mode,selected;
    input Real xx,yx,zx,xy,yy,zy,xz,yz,zz "Body-to-world attitude columns";
    output Real x,y,z,index,panorama;
  protected
    MastLens lens(u=u,v=v,mode=mode,selected=selected);
    PanoramaRay atlas(u=u,v=v);
  equation
    panorama=noEvent(if mode>.5 and mode<1.5 then 1 else 0);
    index=lens.index;
    x=noEvent(if panorama>0 then atlas.forward else xx*lens.forward+xy*lens.port+xz*lens.up);
    y=noEvent(if panorama>0 then atlas.port else yx*lens.forward+yy*lens.port+yz*lens.up);
    z=noEvent(if panorama>0 then atlas.up else zx*lens.forward+zy*lens.port+zz*lens.up);
  end MastRay;

  model MastLookup "Project onto one camera and taper the outer 0.22 radians"
    input Real forward,port,up,camera;
    output Real u,v,weight;
  protected
    MastCalibration lens(camera=camera);
    Real row,column,c,s,angle,limit,scale;
    SurfaceDetail.Ramp edge(value=angle,lower=limit-.22,upper=limit);
  equation
    row=noEvent(floor(camera*.5));
    column=camera-2*row;
    c=cos(lens.azimuthRad);
    s=sin(lens.azimuthRad);
    angle=acos(min(1,max(-1,forward*c+port*s)));
    limit=lens.fovDegrees*3.141592653589793/360;
    scale=(angle/limit)/max(.00001,sin(angle));
    u=(column+.5+.5*(forward*s-port*c)*scale)*.5;
    v=(row+.5+.5*up*scale)*.5;
    weight=1-edge.fraction;
  end MastLookup;

  model MastSample "Accumulate overlapping views of the same ray"
    input Real priorR,priorG,priorB,priorWeight,r,g,b,weight;
    output Real red,green,blue,total;
  equation
    red=priorR+r*weight;
    green=priorG+g*weight;
    blue=priorB+b*weight;
    total=priorWeight+weight;
  end MastSample;

  model PanoramaColor "Normalize radiance across the overlapping lenses"
    input Real r,g,b,total;
    output Real red,green,blue,alpha;
  equation
    red=r/max(.00001,total);
    green=g/max(.00001,total);
    blue=b/max(.00001,total);
    alpha=1;
  end PanoramaColor;

  model EchoPose "Slant range, horizontal bearing, uncertainty and elevation tint"
    input Real x,y,z,heading;
    output Real east,north,rangeM,widthM,red,green,blue;
  equation
    east=cos(heading)*x-sin(heading)*y;
    north=sin(heading)*x+cos(heading)*y;
    rangeM=sqrt(x*x+y*y+z*z);
    widthM=min(.28,.085+.011*rangeM);
    red=noEvent(if z<-.2 then .009 else if z>.2 then .84 else .036);
    green=noEvent(if z<-.2 then .25 else if z>.2 then .59 else .72);
    blue=noEvent(if z<-.2 then .76 else if z>.2 then .05 else .37);
  end EchoPose;

  model EchoVertex "Project a three-sigma covariance ellipse into the eye plane"
    input Real u,v,directionX,directionY,rangeM,widthM;
    output Real x,y,along,across;
  protected
    Real inPlane,axisX,axisY,scale,sigma;
  equation
    inPlane=(directionX^2+directionY^2)/max(1e-20,rangeM*rangeM);
    scale=1/sqrt(max(1e-20,directionX^2+directionY^2));
    axisX=noEvent(if inPlane>.0001 then directionX*scale else 1);
    axisY=noEvent(if inPlane>.0001 then directionY*scale else 0);
    sigma=sqrt(widthM^2*(1-min(1,inPlane))+.075^2*min(1,inPlane));
    along=3*u;
    across=3*v;
    x=axisX*sigma*along-axisY*widthM*across;
    y=axisY*sigma*along+axisX*widthM*across;
  end EchoVertex;

  model EchoSplat "Place each return at its acquisition pose before projecting its uncertainty"
    input Real u,v,centerX,centerY,centerZ,x,y,z,heading;
    input Real xx,yx,zx,xy,yy,zy,xz,yz,zz,x0,y0,z0 "Affine view transform from the ping map";
    output Real right,up,depth,along,across,red,green,blue;
  protected
    EchoPose echo(x=x,y=y,z=z,heading=heading);
    EchoVertex quad(u=u,v=v,directionX=xx*echo.east+xy*echo.north+xz*z,
      directionY=yx*echo.east+yy*echo.north+yz*z,rangeM=echo.rangeM,widthM=echo.widthM);
    Real east,north,height;
  equation
    east=centerX+echo.east;
    north=centerY+echo.north;
    height=centerZ+z;
    right=xx*east+xy*north+xz*height+x0+quad.x;
    up=yx*east+yy*north+yz*height+y0+quad.y;
    depth=zx*east+zy*north+zz*height+z0;
    along=quad.along;
    across=quad.across;
    red=echo.red;
    green=echo.green;
    blue=echo.blue;
  end EchoSplat;

  model EchoPixel "Gaussian return clipped to its measured footprint"
    input Real u,v,r,g,b;
    output Real red,green,blue,alpha;
  protected
    Real radius2;
  equation
    radius2=u*u+v*v;
    red=r;
    green=g;
    blue=b;
    alpha=noEvent(if radius2>9 then 0 else .46*exp(-.5*radius2));
  end EchoPixel;
end SurveyInstrument;
