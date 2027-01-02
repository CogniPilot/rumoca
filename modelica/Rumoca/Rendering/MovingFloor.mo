within Rumoca.Rendering;
package MovingFloor "Studio surface markings, contact shade and height-dependent penumbra"
  model StudioFootprint
    input Real x,y,centerX,centerY,halfWidth,halfDepth;
    output Real gap;
  protected
    Real a,b;
  equation
    a=max(0,abs(x-centerX)-halfWidth);
    b=max(0,abs(y-centerY)-halfDepth);
    gap=sqrt(a*a+b*b);
  end StudioFootprint;

  model Grain "Stationary variation within a physical cell"
    input Real u,v;
    output Real value;
  protected
    Real x,y,a,b,d,t;
  equation
    x=u*.1031;
    y=v*.1031;
    a=x-noEvent(floor(x));
    b=y-noEvent(floor(y));
    d=a*(b+33.33)+b*(a+33.33)+a*(a+33.33);
    t=((a+d)+(b+d))*(a+d);
    value=t-noEvent(floor(t))-.5;
  end Grain;

  model Seam
    input Real distance,width,span;
    output Real amount;
  protected
    Real pixel;
  equation
    pixel=max(.0001,span);
    amount=min(1,max(0,(width-abs(distance))/pixel+.5))*min(1,2*width/pixel);
  end Seam;

  model Joint "Return signed distances before evaluating the pixel derivatives"
    input Real x,y,stepX,stepY;
    output Real dx,dy;
  equation
    dx=(x/stepX-noEvent(floor(x/stepX+.5)))*stepX;
    dy=(y/stepY-noEvent(floor(y/stepY+.5)))*stepY;
  end Joint;

  model StudioJoint "The landing and the floor share an 800 mm tile"
    input Real x,y;
    output Real dx,dy;
  protected
    Joint tile(x=x,y=y,stepX=.8,stepY=.8);
  equation
    dx=tile.dx;
    dy=tile.dy;
  end StudioJoint;

  model StudioGridLines
    input Real x,y,dx,dy,pitchX,pitchY,width;
    output Real ink;
  protected
    Joint joint(stepX=pitchX,stepY=pitchY,x=x,y=y);
    Seam a(distance=joint.dx,width=width,span=dx);
    Seam b(distance=joint.dy,width=width,span=dy);
  equation
    ink=max(a.amount,b.amount);
  end StudioGridLines;

  model StudioGrout
    input Real x,y,dx,dy;
    output Real amount;
  protected
    Seam a(distance=x,width=.002,span=dx);
    Seam b(distance=y,width=.002,span=dy);
  equation
    amount=max(a.amount,b.amount);
  end StudioGrout;

  model StudioTile "Separate movement of the reflected image from wear fixed to the floor"
    input Real east,north,anchorE,anchorN,zoneE,zoneN,blur;
    output Real x,y,gridX,gridY,corner,mask,lod,noise,variation,clearance;
  protected
    Real dx,dy;
    SurfaceDetail.Ramp tip(value=min(dx,dy),lower=.18,upper=.19);
    Grain wear(u=noEvent(floor(east*800)),v=noEvent(floor(north*800)));
    Grain tile(u=noEvent(floor(x/.80)),v=noEvent(floor(y/.80)));
  equation
    x=east-.38;
    y=north;
    gridX=east-anchorE;
    gridY=north-anchorN;
    dx=abs(east-zoneE);
    dy=abs(north-zoneN);
    corner=max(dx,dy)-.365;
    mask=tip.fraction;
    noise=wear.value;
    variation=.018*tile.value;
    lod=blur+.14*noise;
    clearance=100;
  end StudioTile;

  model StudioFloor "Combine the reflected floor, grid, drop zone and soft shadows"
    input Real r,g,b,mr,mg,mb,east,north,range_m,eyeZ,blue,batch;
    input Real gridX,gridY,dx,dy,pitchX,pitchY;
    input Real noise,variation,ao,gap,grout,corner,span,mask;
    output Real red,green,blueOut;
  protected
    Real joint,light,ink,fade,gloss,drop,weight,gain,shine,paint,shade,contact,viewZ;
    StudioGridLines boundary(x=gridX,y=gridY,dx=dx,dy=dy,pitchX=pitchX,pitchY=pitchY,width=.014);
    StudioGridLines grid(x=gridX,y=gridY,dx=dx,dy=dy,pitchX=1,pitchY=1,width=.003);
    SurfaceDetail.Ramp worn(value=range_m,lower=16,upper=65);
    Seam outline(distance=corner,width=.013,span=span);
  equation
    joint=(1-blue)*grout;
    light=.958*batch+(1-batch)*(.935+.065*cos(east*.9+north*.6+.4));
    ink=blue*max(.59*boundary.ink,.135*grid.ink);
    viewZ=eyeZ/max(.000001,range_m);
    fade=1-worn.fraction;
    gloss=(.20+.035*(1-abs(viewZ))-.15*joint)*(1-blue+blue*(.35+.62*fade));
    drop=(1-batch)*outline.amount*mask*.95;
    contact=(1-batch)*(.23*exp(-31*gap)+.16*exp(-3.5*gap));
    shade=max(.075,1-(ao+contact));
    weight=(1-drop)*(1-.31*joint);
    gain=(light+noise*.011+variation)*(1-ink)*(1-gloss)*weight;
    shine=gloss*weight;
    paint=ink*light*(1-gloss)*weight;
    red=(r*gain+.94*paint+mr*shine+.95*drop)*shade;
    green=(g*gain+.966*paint+mg*shine+.36*drop)*shade;
    blueOut=(b*gain+.98*paint+mb*shine+.07*drop)*shade;
  end StudioFloor;

  model StudioStep "Tread coordinates and edge distances in a flight's local frame"
    input Real east,north,up,u,v,front,back,top,halfWidth;
    output Real x,y,edge,down,side,rear;
  equation
    x=east*u+north*v;
    y=north*u-east*v;
    edge=x-front;
    down=top-up;
    side=halfWidth-abs(y);
    rear=back-x;
  end StudioStep;

  model StudioStepShade
    input Real x,y,up,edge,down,side,rear,edgeSpan,downSpan,riser,landing,top,gap,contact,grout;
    input Real r,g,b;
    output Real red,green,blue;
  protected
    Real crease,base,shade,trim,face,scale;
    SurfaceDetail.Ramp upper(value=down,lower=0,upper=.009);
    SurfaceDetail.Ramp front(value=edge,lower=0,upper=.009);
    SurfaceDetail.Ramp skirt(value=side,lower=0,upper=.009);
    Seam joint(distance=down-.032,width=.0016,span=downSpan);
    Seam stripe(distance=edge-.034,width=.006,span=edgeSpan);
    Grain grain(u=noEvent(floor(x*700))+up,v=noEvent(floor(y*700))+up);
  equation
    face=1-upper.fraction;
    crease=(1-landing)*exp(-abs(rear)*27)*face;
    base=max(0,1-abs(riser-down)/riser)^4*(1-front.fraction);
    shade=(1-.165*crease-.16*base)*(1-.28*exp(-up*22)-.11*exp(-up*2.8))
      *(1-.20*joint.amount)*(1-.14*(1-skirt.fraction)*exp(-abs(rear)*7)*(1-landing))
      *(1-(.62*exp(-gap*48)+.18*exp(-gap*7))*face*top*contact);
    trim=stripe.amount*face*(1-landing);
    scale=shade*(1-.24*grout*landing*face-.22*trim)+.018*grain.value;
    red=r*scale;
    green=g*scale;
    blue=b*scale;
  end StudioStepShade;

  model StudioProjection "Project the occluder along the key light onto the receiver"
    input Real x,y,z,slopeX,slopeZ;
    output Real u,v;
  equation
    u=x-slopeX*y;
    v=z-slopeZ*y;
  end StudioProjection;

  model StudioBands "The four shadow channels partition the caster by elevation"
    input Real elevation;
    output Real shoe,knee,body,head;
  protected
    SurfaceDetail.Ramp foot(value=elevation,lower=.004,upper=.075);
    SurfaceDetail.Ramp low(value=elevation,lower=.08,upper=.47);
    SurfaceDetail.Ramp high(value=elevation,lower=.5,upper=1.48);
  equation
    shoe=1-foot.fraction;
    knee=foot.fraction-low.fraction;
    body=low.fraction-high.fraction;
    head=high.fraction;
  end StudioBands;

  model StudioBlur "Projected width of each height band in texels"
    input Real x,y,originX,originY,scale,width,dx,dy;
    output Real u,v,enabled,shoe,knee,body,head,ambient;
  protected
    Real density,d;
  equation
    u=(x-originX)*scale+.5;
    v=(y-originY)*scale+.5;
    enabled=noEvent(if max(abs(u-.5),abs(v-.5))>.5 or scale<=0 then 0 else 1);
    density=width*scale;
    d=max(max(dx,dy)*density,1);
    shoe=max(d,.008*density);
    knee=max(d,.019*density);
    body=max(d,.034*density);
    head=max(d,.049*density);
    ambient=log(max(d,.086*density))/log(2);
  end StudioBlur;

  model StudioTap "Four corners of the penumbra footprint for one height band"
    input Real u,v,width,height,diameter;
    output Real west,east,south,north,level;
  protected
    Real du,dv;
  equation
    du=.38*diameter/width;
    dv=.38*diameter/height;
    west=u-du;
    east=u+du;
    south=v-dv;
    north=v+dv;
    level=log(max(1,diameter))/log(2);
  end StudioTap;

  model StudioShadow "Combine four samples of each band and a broad ambient sample"
    input Real s1,s2,s3,s4,k1,k2,k3,k4,b1,b2,b3,b4,h1,h2,h3,h4,ambient;
    output Real occlusion;
  protected
    Real shoe,knee,body,head;
  equation
    shoe=s1+s2+s3+s4;
    knee=k1+k2+k3+k4;
    body=b1+b2+b3+b4;
    head=h1+h2+h3+h4;
    occlusion=min(.45,(.56*shoe+.42*knee+.41*body+.39*head)*.25)+.23*ambient;
  end StudioShadow;
  annotation(Documentation(info="<html>
<p><code>StudioFootprint</code> takes half widths and returns distance to an axis-aligned
rectangle. Points inside it have zero gap. Outside a corner the distance uses both horizontal
offsets.</p>
</html>"));
end MovingFloor;
