// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package BeachTowel "Deformed cloth shared by the visible boardwalk towel and wheel contact"
  constant Real width=1.38,length=.64,columns=64,rows=32,yaw=.037,cell=.05;

  model Layout
    output Real towelWidth,towelLength,towelColumns,towelRows,towelYaw;
  equation
    towelWidth=width;
    towelLength=length;
    towelColumns=columns;
    towelRows=rows;
    towelYaw=yaw;
  end Layout;

  model Origin
    input Real east,north;
    output Real x,y;
  equation
    x=east-.45;
    y=north+.23;
  end Origin;

  model Vertex "A diagonal pull gathers one corner and lifts the cloth inside the hems"
    input Real i,j;
    output Real east,north,z;
  protected
    Real u,v,x,y,corner,ridge,gathered,fold,ripple,hem;
  equation
    u=i/columns;
    v=1-j/rows;
    x=(u-.5)*width;
    y=(v-.5)*length;
    corner=exp(-((u-.98)/.17)^2-((v-.12)/.43)^2);
    east=x+.032*(v-.5)+.017*sin(6.4*v+.8)*cos(3.6*u)-.048*corner;
    north=y+.022*sin(5.7*u-.5)+.014*sin(12*u+1.4)*v+.033*corner;
    ridge=x+.20+.64*y+.037*sin(10*y);
    gathered=exp(-(ridge/.056)^2)*(.54+.46*v);
    fold=exp(-((x-.50+.58*y)/.032)^2)*u^2;
    ripple=exp(-((y+.15-.07*sin(5*x+.6))/.042)^2)*(.45+.55*u);
    hem=min(1,min(min(i,columns-i),min(j,rows-j)));
    z=.0005+hem*(.0009+.0035*gathered+.0026*fold+.0015*ripple);
  end Vertex;

  model Patch "Precompute local barycentric coordinates from the actual Float32 vertices"
    input Real x,y,z,bx,by,bz,cx,cy,cz;
    output Real ax,ay,ux,uy,gx,gy,i0,i1,j0,j1;
  protected
    Real dx,dy,ex,ey,det;
  equation
    dx=bx-x;
    dy=by-y;
    ex=cx-x;
    ey=cy-y;
    det=dx*ey-dy*ex;
    ax=ey/det;
    ay=-ex/det;
    ux=-dy/det;
    uy=dx/det;
    gx=((bz-z)*ey-(cz-z)*dy)/det;
    gy=(dx*(cz-z)-ex*(bz-z))/det;
    i0=noEvent(floor(min(x,min(bx,cx))/cell));
    i1=noEvent(floor(max(x,max(bx,cx))/cell));
    j0=noEvent(floor(min(y,min(by,cy))/cell));
    j1=noEvent(floor(max(y,max(by,cy))/cell));
  end Patch;

  model Probe
    input Real x,y,ox,oy;
    output Real inside,u,v,i,j;
  protected
    Real dx,dy;
  equation
    dx=x-ox;
    dy=y-oy;
    inside=noEvent(if abs(dx)<=.77 and abs(dy)<=.4 then 1 else 0);
    u=cos(yaw)*dx+sin(yaw)*dy;
    v=-sin(yaw)*dx+cos(yaw)*dy;
    i=noEvent(floor(u/cell));
    j=noEvent(floor(v/cell));
  end Probe;

  model Contact "Retain the underlying deck slope when adding the local crease"
    input Real u,v,x,y,z,ax,ay,bx,by,gx,gy,slopeX,slopeY;
    output Real inside,height,sx,sy;
  protected
    Real dx,dy,a,b;
  equation
    dx=u-x;
    dy=v-y;
    a=ax*dx+ay*dy;
    b=bx*dx+by*dy;
    inside=noEvent(if a>=-1e-8 and b>=-1e-8 and a+b<=1+1e-8 then 1 else 0);
    height=z+gx*dx+gy*dy;
    sx=slopeX+(cos(yaw)*gx-sin(yaw)*gy);
    sy=slopeY+(sin(yaw)*gx+cos(yaw)*gy);
  end Contact;
  annotation(Documentation(info="<html>
<p>The cloth spans 1.38 by 0.64 m.
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.BeachTowel.Vertex\">Vertex</a> gives
the deformed position of each sample, including the raised corner. Use
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.BeachTowel.Contact\">Contact</a> to
add the local crease to the deck, retaining the deck slopes. Check the
<code>inside</code> output before using the cloth height.</p>
</html>"));
end BeachTowel;
