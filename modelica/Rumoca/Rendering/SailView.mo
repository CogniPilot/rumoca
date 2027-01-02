// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SailView "Reference sailcloth cuts, batten pockets and telltale windows"
  import Plan=Rumoca.Marine.Sailing.SailPlan;
  constant Real rows=6,columns=4;
  constant Real tolerance=1e-12;
  constant Real mainSpan=7.36,mainFoot=2.78,jibSpan=4.40,jibFoot=1.76;

  model Section "Port ordinates at the third vertex of each row below the head"
    input Real index;
    output Real count,offset;
  protected
    Real sail,row;
  equation
    count=2*(rows-1);
    sail=noEvent(floor(index/(rows-1)));
    row=index-sail*(rows-1);
    offset=3*((sail*rows+row)*columns+2)+1;
  end Section;

  model Layout "Nominal cloth for remote boats without a measured mesh"
    input Real jib;
    output Real stations,cols,battens,telltales;
  equation
    stations=rows;
    cols=columns;
    battens=noEvent(if jib>0 then 4 else 8);
    telltales=noEvent(if jib>0 then 2 else 3);
  end Layout;

  model Batten "Zero-based pocket index on either reference sail"
    input Real jib,index;
    output Real luff,leech;
  equation
    luff=noEvent(if jib>0 then
      (if index<1 then Plan.jibLuff[1] elseif index<2 then Plan.jibLuff[2]
       elseif index<3 then Plan.jibLuff[3] else Plan.jibLuff[4])
      elseif index<1 then Plan.mainLuff[1] elseif index<2 then Plan.mainLuff[2]
      elseif index<3 then Plan.mainLuff[3] elseif index<4 then Plan.mainLuff[4]
      elseif index<5 then Plan.mainLuff[5] elseif index<6 then Plan.mainLuff[6]
      elseif index<7 then Plan.mainLuff[7] else Plan.mainLuff[8]);
    leech=noEvent(if jib>0 then
      (if index<1 then Plan.jibLeech[1] elseif index<2 then Plan.jibLeech[2]
       elseif index<3 then Plan.jibLeech[3] else Plan.jibLeech[4])
      elseif index<1 then Plan.mainLeech[1] elseif index<2 then Plan.mainLeech[2]
      elseif index<3 then Plan.mainLeech[3] elseif index<4 then Plan.mainLeech[4]
      elseif index<5 then Plan.mainLeech[5] elseif index<6 then Plan.mainLeech[6]
      elseif index<7 then Plan.mainLeech[7] else Plan.mainLeech[8]);
  end Batten;

  model Panel "Cloth vertex and the two triangles rooted at it, across a row from luff to leech"
    input Real row,column,luff,leech;
    output Real u,v,t,a,b,c,d;
  equation
    u=column/(columns-1);
    v=luff+u*(leech-luff);
    t=1-v;
    a=columns*row+column;
    b=a+1;
    c=b+columns;
    d=a+columns;
  end Panel;

  model Station "A row on either the reference cut or a refined solver mesh"
    input Real row,total;
    output Real nominal,pocket,lower,upper,t;
  equation
    nominal=row/max(1,total-1);
    pocket=noEvent(if row>0 and row<total-1 then 1 else 0);
    lower=(noEvent(floor(row))+1)*columns-1;
    upper=lower+columns;
    t=row-noEvent(floor(row));
  end Station;

  model Tip "Attach the cap to the leech with its long axis along the last panel chord"
    input Real t,ax,ay,az,bx,by,bz,ix,iy,iz,jx,jy,jz;
    output Real x,y,z,cx,cy,cz,ux,uy,uz,nx,ny,nz,visible;
  protected
    Real dx,dy,dz,scale;
    PathView.Axes axes(ax=cx,ay=cy,az=cz,bx=bx-ax,by=by-ay,bz=bz-az);
  equation
    x=ax+t*(bx-ax);
    y=ay+t*(by-ay);
    z=az+t*(bz-az);
    dx=x-(ix+t*(jx-ix));
    dy=y-(iy+t*(jy-iy));
    dz=z-(iz+t*(jz-iz));
    scale=1/max(tolerance,sqrt(dx^2+dy^2+dz^2));
    cx=dx*scale;
    cy=dy*scale;
    cz=dz*scale;
    ux=axes.yx;
    uy=axes.yy;
    uz=axes.yz;
    nx=-axes.zx;
    ny=-axes.zy;
    nz=-axes.zz;
    visible=axes.valid;
  end Tip;

  model Sleeve "Lay a 105 mm sewn band along a panel edge with a continuous weave phase"
    input Real jib,leech,w,h,u,v,s,t;
    output Real x,y,shear,length,tile,start,top,band;
  protected
    Real chord;
  equation
    chord=noEvent(if jib>0 then jibFoot*max(.16,leech) else mainFoot*max(.16,1-(1-leech)^2.3));
    band=h*.105/noEvent(if jib>0 then jibSpan else mainSpan);
    top=-band/2;
    x=u*w;
    y=v*h;
    length=(s-u)*w;
    shear=h*(t-v)/max(tolerance,length);
    tile=w*.42/chord;
    start=tile*noEvent(floor(x/tile))-x;
  end Sleeve;

  model Pattern "Reference flat mesh in metres, when no solver mesh is available"
    input Real jib,u,v,leech;
    output Real x,z;
  protected
    Real s,i,t,a,b,girth;
  equation
    s=(rows-1)*leech;
    i=min(rows-2,noEvent(floor(s)));
    t=s-i;
    a=noEvent(if i<1 then Plan.mainGirth[1] elseif i<2 then Plan.mainGirth[2]
      elseif i<3 then Plan.mainGirth[3] elseif i<4 then Plan.mainGirth[4] else Plan.mainGirth[5]);
    b=noEvent(if i<1 then Plan.mainGirth[2] elseif i<2 then Plan.mainGirth[3]
      elseif i<3 then Plan.mainGirth[4] elseif i<4 then Plan.mainGirth[5] else Plan.mainGirth[6]);
    girth=noEvent(if jib>0 then 1-Plan.jibTaper*leech else (1-t)*a+t*b);
    x=noEvent(if jib>0 then -2.10*v-u*jibFoot*girth else -u*mainFoot*girth);
    z=noEvent(if jib>0 then jibSpan*v-u*.38*(1-leech) else mainSpan*v-u*.3713*(1-leech));
  end Pattern;

  model Edge "Edge station and interpolation weight in the nominal, unstrained cloth"
    input Real fraction,column;
    output Real lower,upper,t;
  protected
    Real position,row;
  equation
    position=(rows-1)*fraction;
    row=min(rows-2,noEvent(floor(position)));
    lower=3*(row*columns+column);
    upper=lower+3*columns;
    t=position-row;
  end Edge;

  model Interpolate "Seam endpoint on a flat triangle edge"
    input Real ax,az,bx,bz,t;
    output Real x,z;
  equation
    x=ax+t*(bx-ax);
    z=az+t*(bz-az);
  end Interpolate;

  model Boundary "Intersection interval for a single nonnegative barycentric coordinate"
    input Real initialWeight,finalWeight;
    output Real first,last,delta;
  equation
    delta=finalWeight-initialWeight;
    first=noEvent(if delta>tolerance then -initialWeight/max(tolerance,delta) else 0);
    last=noEvent(if delta< -tolerance then -initialWeight/min(-tolerance,delta)
      elseif abs(delta)<=tolerance and initialWeight< -tolerance then 0 else 1);
  end Boundary;

  model Clip "Clip a straight seam in the cut pattern before deforming the cloth"
    input Real ax,az,bx,bz,cx,cz,x0,z0,x1,z1;
    output Real valid,first,a0,b0,c0,a1,b1,c1;
  protected
    Real dx,dz,ex,ez,det,divisor,wa,wb,wc,ub,uc,last;
    Boundary a(initialWeight=wa,finalWeight=1-ub-uc);
    Boundary b(initialWeight=wb,finalWeight=ub);
    Boundary c(initialWeight=wc,finalWeight=uc);
  equation
    dx=bx-ax;
    dz=bz-az;
    ex=cx-ax;
    ez=cz-az;
    det=dx*ez-dz*ex;
    divisor=noEvent(if abs(det)<tolerance then 1 else det);
    wb=((x0-ax)*ez-(z0-az)*ex)/divisor;
    wc=(dx*(z0-az)-dz*(x0-ax))/divisor;
    wa=1-wb-wc;
    ub=((x1-ax)*ez-(z1-az)*ex)/divisor;
    uc=(dx*(z1-az)-dz*(x1-ax))/divisor;
    first=max(0,max(a.first,max(b.first,c.first)));
    last=min(1,min(a.last,min(b.last,c.last)));
    valid=noEvent(if abs(det)>=tolerance and last-first>1e-9 then 1 else 0);
    a0=wa+first*a.delta;
    b0=wb+first*b.delta;
    c0=wc+first*c.delta;
    a1=wa+last*a.delta;
    b1=wb+last*b.delta;
    c1=wc+last*c.delta;
  end Clip;

  model Texel "Barycentric cloth attachment in texture space with downward vertical coordinate"
    input Real wa,wb,wc,ua,va,ub,vb,uc,vc;
    output Real u,v;
  equation
    u=wa*ua+wb*ub+wc*uc;
    v=1-(wa*va+wb*vb+wc*vc);
  end Texel;

  model Pocket "Tape anchors and centre of the vinyl pattern relative to one cloth panel"
    input Real ax,az,bx,bz,cx,cz;
    output Real x,z,tapeX,lowerZ,upperZ;
  equation
    x=.40*ax+.12*bx+.48*cx;
    z=.40*az+.12*bz+.48*cz;
    tapeX=x-.110;
    lowerZ=z-.013;
    upperZ=z+.013;
  end Pocket;

  model Seam "Endpoints of a window or stitch in the flat cut"
    input Real x,z,ax,az,bx,bz;
    output Real x0,z0,x1,z1;
  equation
    x0=x+ax;
    z0=z+az;
    x1=x+bx;
    z1=z+bz;
  end Seam;

  model RibbonHinge "Two links per face of the twelve-ribbon telltale frame"
    input Real index;
    output Real hinges,faces,frameStride,stateStride,prior,point,following,halfWidth;
  equation
    hinges=3;
    faces=12;
    frameStride=12;
    stateStride=2*hinges*3;
    prior=3*max(0,index-1);
    point=3*index;
    following=3*min(hinges-1,index+1);
    halfWidth=noEvent(if index<1 then .00264 else .0055);
  end RibbonHinge;

  model RibbonEdge "Edges of a telltale across its local tangent, narrowed at the adhesive pad"
    input Real x,y,z,ax,ay,az,bx,by,bz,nx,ny,nz,halfWidth;
    output Real x0,y0,z0,x1,y1,z1;
  protected
    PathView.Axes axes(ax=bx-ax,ay=by-ay,az=bz-az,bx=nx,by=ny,bz=nz);
  equation
    x0=x-halfWidth*axes.zx;
    y0=y-halfWidth*axes.zy;
    z0=z-halfWidth*axes.zz;
    x1=x+halfWidth*axes.zx;
    y1=y+halfWidth*axes.zy;
    z1=z+halfWidth*axes.zz;
  end RibbonEdge;

  model Window "Three rounded corners of a triangular telltale window in the flat pattern"
    input Real index;
    output Real x,z,count;
  protected
    Real corner,t,a,b,c;
  equation
    count=15;
    corner=noEvent(floor(index/5));
    t=(index-5*corner)/4;
    a=.13*(1-t)^2;
    c=.13*t^2;
    b=1-a-c;
    x=-.375*noEvent(if corner<1 then a+c elseif corner<2 then b+c else a+b);
    z=.125*noEvent(if corner<1 then c-a elseif corner<2 then b-c else a-b);
  end Window;

  model Stitch "Continue a zigzag at constant spacing, carrying the unused length to the next edge"
    input Real ax,az,bx,bz,remaining,index;
    output Real x,z,advance,finished;
  protected
    Real dx,dz,length,inset;
  equation
    dx=bx-ax;
    dz=bz-az;
    length=sqrt(dx^2+dz^2);
    finished=noEvent(if remaining>=length then 1 else 0);
    inset=noEvent(if index-2*floor(index/2)>0 then .009 else .0035);
    x=ax+(remaining*dx-dz*inset)/max(tolerance,length);
    z=az+(remaining*dz+dx*inset)/max(tolerance,length);
    advance=noEvent(if finished>0 then remaining-length else remaining+.009);
  end Stitch;
  annotation(Documentation(info="<html>
<p>The reference cloth uses six rows and four columns. Follow the ordering in
<code>Section</code> for the port offsets when comparing the reference shape with measured
sail geometry.</p>
</html>"));
end SailView;
