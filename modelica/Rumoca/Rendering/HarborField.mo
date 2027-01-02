within Rumoca.Rendering;
package HarborField "Harbor illumination, sediment transport, and fauna presentation"
  import Rumoca.Rendering.SurfaceDetail.Ramp;

  model SailingStart "Hobie abeam of the committee boat or sloop aiming eight metres off midline"
    input Real catamaran,courseBearing,weatherBearing,gateEast,gateNorth,lineLength;
    output Real launchEast,launchNorth,launchHeading,launchSpeed;
  protected
    constant Real pi=atan2(0,-1);
    constant Real downwind=14;
    constant Real sloopAngle=48*pi/180;
    Real alongLine;
  equation
    alongLine=noEvent(if catamaran>0 then lineLength/2 else 8+downwind*sin(sloopAngle)/cos(sloopAngle));
    launchEast=gateEast+downwind*cos(courseBearing)-alongLine*sin(courseBearing);
    launchNorth=gateNorth+downwind*sin(courseBearing)+alongLine*cos(courseBearing);
    launchHeading=noEvent(if catamaran>0 then weatherBearing-pi/2 else courseBearing-pi+sloopAngle);
    launchSpeed=noEvent(if catamaran>0 then 2.4 else 1.2);
  end SailingStart;

  model WreckApproach "Submarine sightline and a parallel swimming pass clear of either hull end"
    input Real east,north,halfLength,halfBeam,approachEast,approachNorth,targetEast;
    output Real heading,x,y,yaw;
  equation
    heading=atan2(north-approachNorth,targetEast-approachEast);
    x=east+noEvent(if approachEast>east then halfLength+7 else -(halfLength+7));
    y=north-halfBeam-4.5;
    yaw=noEvent(if approachEast>east then atan2(0,-1) else 0);
  end WreckApproach;

  model SurveyCell "ENU lookup into the north-first harbor or east-first island survey"
    input Real east,north,centerEast,centerNorth,width,height,columns,rows,northFirst;
    output Real inside,sw,se,nw,ne,u,v,dx,dy;
  protected
    Real x,y,i,j,eastStride,northStride;
  equation
    dx=width/columns;
    dy=height/rows;
    x=(east-centerEast+width/2)/dx;
    y=(north-centerNorth+height/2)/dy;
    // The harbor uses its constant datum at the rim. The island includes its last node.
    inside=noEvent(if northFirst>0 then
        (if x>0 and y>0 and x<columns and y<rows then 1 else 0)
      else (if x>=0 and y>=0 and x<=columns and y<=rows then 1 else 0));
    i=noEvent(min(columns-1,max(0,floor(x))));
    j=noEvent(min(rows-1,max(0,floor(y))));
    u=x-i;
    v=y-j;
    eastStride=noEvent(if northFirst>0 then rows+1 else 1);
    northStride=noEvent(if northFirst>0 then 1 else columns+1);
    sw=i*eastStride+j*northStride;
    se=sw+eastStride;
    nw=sw+northStride;
    ne=se+northStride;
  end SurveyCell;

  model SurveyFacet "Slope for contact and unit upward normal for the viewer"
    input Real a,b,c,d,u,v,dx,dy,rising;
    output Real height,eastSlope,northSlope,nx,ny,nz;
  equation
    (height,eastSlope,northSlope)=Rumoca.Marine.Harbor.BedGrid.facet(a,b,c,d,u,v,dx,dy,rising);
    nz=1/sqrt(1+eastSlope*eastSlope+northSlope*northSlope);
    nx=-eastSlope*nz;
    ny=-northSlope*nz;
  end SurveyFacet;

  model SunRay "Refracted sun, advected periodic flux and shadow camera"
    input Real seconds,on,sunX,sunY,sunZ,storm,lastX,lastY,lastZ;
    output Real strength,lit,rayX,rayY,rayZ,shiftX,shiftY,refresh,lightX,lightY,lightZ;
  protected
    Real direct;
  equation
    direct=on*max(0,sunZ)*(1-0.8*storm);
    lit=noEvent(if direct>0.001 then 1 else 0);
    strength=lit*direct;
    shiftX=0.043*seconds-noEvent(floor(0.043*seconds));
    shiftY=0.058*seconds-noEvent(floor(0.058*seconds));
    rayX=-sunX/SeaGlint.waterIndex;
    rayY=-sunY/SeaGlint.waterIndex;
    rayZ=-sqrt(max(0,1-rayX*rayX-rayY*rayY));
    refresh=noEvent(if (rayX-lastX)^2+(rayY-lastY)^2+(rayZ-lastZ)^2>0.000025 then 1 else 0);
    lightX=16-40*rayX;
    lightY=-40*rayY;
    lightZ=-10-40*rayZ;
  end SunRay;

  model FluxSite "Wreck-plane projection shared by the seabed and moving swimmers"
    input Real x,y,z,rayX,rayY,rayZ,shiftX,shiftY;
    output Real u,v,skin,bed;
  protected
    Real scale,s,t,margin;
    Ramp skinFade(value=margin,lower=0,upper=0.08);
    Ramp bedFade(value=margin,lower=0,upper=0.10);
  equation
    scale=(-13.7-z)/min(-0.05,rayZ);
    s=(x+rayX*scale-16)/64+0.5;
    t=(y+rayY*scale)/64+0.5;
    margin=min(min(s,1-s),min(t,1-t));
    u=s*(64/12)+shiftX;
    v=t*(64/12)+shiftY;
    skin=skinFade.fraction;
    bed=bedFade.fraction;
  end FluxSite;

  model SkinLight "Color absorption and transmitted sun on a submerged animal"
    input Real r,g,b,level,z,strength,coverage,texel;
    output Real red,green,blue;
  protected
    Real depth,span,gain;
    Ramp submerged(value=depth,lower=0.02,upper=0.32);
  equation
    depth=max(0,level-z);
    span=min(depth,12);
    gain=coverage*submerged.fraction*strength*min(2.3,max(-0.55,texel/0.13-0.90));
    red=r*exp(-span*0.10)*(1+0.30*gain);
    green=g*exp(-span*0.037)*(1+0.46*gain);
    blue=b*exp(-span*0.018)*(1+0.50*gain);
  end SkinLight;

  model BedShadow "Clip coordinates to the orthographic shadow map"
    input Real x,y,z;
    output Real u,v,depth,inside;
  equation
    u=0.5*x+0.5;
    v=0.5*y+0.5;
    depth=0.5*z+0.5-0.00032;
    inside=noEvent(if max(abs(x),max(abs(y),abs(z)))<1 then 1 else 0);
  end BedShadow;

  model BedFlux "Sheltered deep terrain receives only direct refracted light"
    input Real r,g,b,shore,coverage,strength,depth,blocker,texel;
    output Real red,green,blue;
  protected
    Real gain;
  equation
    gain=noEvent(if depth<=blocker then (1-shore)*coverage*strength*min(3,max(0,texel/0.13-1)) else 0);
    red=r*(1+0.55*gain);
    green=g*(1+0.86*gain);
    blue=b*(1+0.77*gain);
  end BedFlux;

  model ShoreFluxSite "Two crossing wave trains on the sea floor"
    input Real x,y,shiftX,shiftY;
    output Real u,v,crossU,crossV;
  equation
    u=0.34*x+shiftX;
    v=0.34*y+shiftY;
    crossU=(0.8*x-0.6*y)*0.21-shiftY;
    crossV=(0.6*x+0.8*y)*0.21-shiftX;
  end ShoreFluxSite;

  model ShoreFlux "Depth-dependent attenuation of refracted sunlight near shore"
    input Real r,g,b,shore,strength,depth,texel,crossSea;
    output Real red,green,blue;
  protected
    Real focus,gain;
    Ramp enter(value=depth,lower=0.03,upper=0.35);
    Ramp leaveWater(value=depth,lower=4,upper=12);
  equation
    focus=min(3,max(-0.44,(0.70*texel+0.30*crossSea)/0.13-1));
    gain=shore*strength*enter.fraction*(1-leaveWater.fraction)*focus;
    red=r*exp(-0.111*depth)*(1+0.52*gain);
    green=g*exp(-0.042*depth)*(1+0.84*gain);
    blue=b*exp(-0.019*depth)*(1+0.79*gain);
  end ShoreFlux;

  model Seagrass "Swell phase at a rooted blade, bending quadratically toward the tip"
    input Real x,y,z,originX,originY,offsetX,offsetY,scaleZ,seconds;
    output Real east,north;
  protected
    Real bend,wave,rootX,rootY;
  equation
    rootX=originX+offsetX;
    rootY=originY+offsetY;
    bend=z*z*scaleZ;
    wave=sin(0.81*seconds+rootX*0.28+rootY*0.17-0.9*z);
    east=x+bend*0.15*wave;
    north=y+bend*(0.07*sin(0.64*seconds+0.32*rootY)+0.045*wave);
  end Seagrass;

  model Mote "Periodic camera-centred sediment field"
    input Real x,y,z,originX,originY,eyeX,eyeY,eyeZ;
    output Real east,north,up,opacity;
  protected
    Real dx,dy,u,v;
    Ramp edge(value=sqrt(u*u+v*v),lower=26,upper=39);
  equation
    dx=x+originX-eyeX;
    dy=y+originY-eyeY;
    u=dx-80*noEvent(floor((dx+40)/80));
    v=dy-80*noEvent(floor((dy+40)/80));
    east=eyeX-originX+u;
    north=eyeY-originY+v;
    up=z+min(0,eyeZ+9);
    opacity=1-edge.fraction;
  end Mote;

  model MoteOpacity "Soft edge within a point sprite"
    input Real u,v,opacity,fade;
    output Real alpha;
  protected
    Ramp edge(value=sqrt((u-0.5)^2+(v-0.5)^2),lower=0.06,upper=0.5);
  equation
    alpha=opacity*fade*(1-edge.fraction);
  end MoteOpacity;

  model MoteDrift "Advection of suspended particles"
    input Real seconds;
    output Real x,y,z;
  equation
    x=0.35*sin(seconds*0.23);
    y=0.15*sin(seconds*0.18);
    z=0.14*cos(seconds*0.12);
  end MoteDrift;

  model Palm "Trunk drag and frond flutter under wind loading"
    input Real x,y,z,tree,height,span,windX,windY,seconds;
    output Real east,north,up;
  protected
    Real speed2,load,scale,dx,dy,phase,trunk,sway,leaf,flutter,along,across;
  equation
    speed2=windX*windX+windY*windY;
    load=speed2/(42.25+speed2);
    scale=1/sqrt(max(0.000001,speed2));
    dx=windX*scale;
    dy=windY*scale;
    phase=(0.81+0.073*tree)*seconds+tree*2.39;
    trunk=load*height*height;
    sway=0.84+0.24*sin(phase)+0.11*sin(1.7*phase+0.5);
    leaf=load*span*span;
    flutter=(2.4+0.055*sqrt(speed2))*seconds+6*span+tree;
    along=trunk*sway+leaf*0.23;
    across=trunk*0.15*cos(0.91*phase)+leaf*0.11*sin(flutter);
    east=x+dx*along-dy*across;
    north=y+dy*along+dx*across;
    up=z+leaf*(0.18*sin(flutter+0.7)-0.12);
  end Palm;

  model SwimPose "Actuated or instance-offset phase in a cyclic sequence of fish meshes"
    input Real phase,member,indexOffset,amplitude,rate,instanceId,count;
    output Real first,second,weightA,weightB;
  protected
    Real angle,wrapped,t,gain;
  equation
    angle=noEvent(if member>0 then indexOffset+phase*rate else phase+instanceId*3.81966011);
    gain=noEvent(if member>0 then amplitude else 1);
    wrapped=angle-count*noEvent(floor(angle/count));
    first=noEvent(floor(wrapped));
    second=noEvent(if first+1>=count then 0 else first+1);
    t=wrapped-first;
    weightA=gain*(1-t);
    weightB=gain*t;
  end SwimPose;

  model SwimBlend "Apply the same cyclic interpolation to positions and normals"
    input Real x,y,z,ax,ay,az,bx,by,bz,weightA,weightB;
    output Real px,py,pz;
  equation
    px=x+weightA*(ax-x)+weightB*(bx-x);
    py=y+weightA*(ay-y)+weightB*(by-y);
    pz=z+weightA*(az-z)+weightB*(bz-z);
  end SwimBlend;

  model Billow "Three octaves of coherent spray density"
    input Real x,y;
    output Real density;
  protected
    ValueNoise coarse(x=x,y=y,phaseX=127.1,phaseY=311.7,gain=43758.5453);
    ValueNoise middle(x=2.1*x+7,y=2.1*y+7,phaseX=127.1,phaseY=311.7,gain=43758.5453);
    ValueNoise fine(x=4.3*x-2,y=4.3*y-2,phaseX=127.1,phaseY=311.7,gain=43758.5453);
  equation
    density=0.56*coarse.amplitude+0.28*middle.amplitude+0.16*fine.amplitude;
  end Billow;

  model MistPoint "Apparent droplet diameter and per-particle noise offset"
    input Real width,pixels,projectionY,viewZ,index;
    output Real sizePx,seed;
  equation
    sizePx=min(128,max(1,0.5*pixels*projectionY*width/max(0.1,-viewZ)));
    seed=index*0.713;
  end MistPoint;

  model MistColor "Turbulent translucent edge of spray"
    input Real u,v,seed,opacity,r,g,b;
    output Real red,green,blue,alpha;
  protected
    Real x,y,gain,a;
    Billow mist(x=2.2*x+seed,y=2.2*y+seed*0.37);
    Ramp edge(value=sqrt(x*x+y*y)+0.48*(mist.density-0.45),lower=0.10,upper=0.9);
    Ramp fill(value=mist.density,lower=0.14,upper=0.78);
  equation
    x=2*u-1;
    y=2*v-1;
    gain=0.82+0.28*mist.density;
    a=opacity*(1-edge.fraction)*fill.fraction;
    red=r*gain;
    green=g*gain;
    blue=b*gain;
    alpha=noEvent(if a<0.006 then 0 else a);
  end MistColor;

  model CurtainPoint "Rising rim of displaced water"
    input Real x,y,z,row;
    output Real east,north,up;
  equation
    east=x*(0.68+0.32*row);
    north=y*(0.68+0.32*row);
    up=-0.08+z*row;
  end CurtainPoint;

  model CurtainColor "Folds and openings in a breaking sheet around a breach"
    input Real u,v,age,strength;
    output Real red,green,blue,alpha;
  protected
    Real x,y,blend,a;
    Billow folds(x=x*19+2*v,y=y*19+age*0.7);
    Billow holes(x=x*35+5*v,y=y*35+age*0.6);
    Ramp lip(value=v,lower=0.98,upper=0.998);
    Ramp torn(value=v,lower=0.72+0.22*folds.density,upper=1);
    Ramp lace(value=holes.density+0.14*folds.density,lower=0.16+0.35*v+0.16*min(age,1),upper=0.70);
  equation
    x=sin(u*6.2831853);
    y=cos(u*6.2831853);
    blend=0.18+0.80*folds.density;
    a=strength*(1-torn.fraction)*lace.fraction*(0.76-0.18*v)*(1-lip.fraction);
    red=0.40+0.54*blend;
    green=0.58+0.40*blend;
    blue=0.64+0.36*blend;
    alpha=noEvent(if a<0.016 then 0 else a);
  end CurtainColor;

  model TerrainPoint "Place a survey tile in the harbor frame"
    input Real x,y,z,offsetX,offsetY,offsetZ;
    output Real east,north,up;
  equation
    east=x+offsetX;
    north=y+offsetY;
    up=z+offsetZ;
  end TerrainPoint;

  model BedZone "Transition from the deep basin to the wet shore"
    input Real z,sea,strength;
    output Real shore,roughness,deepLit,shoreLit;
  protected
    Ramp coast(value=z,lower=-13.7,upper=-7);
  equation
    shore=coast.fraction;
    roughness=0.86;
    deepLit=noEvent(if strength>0 and shore<1 then 1 else 0);
    shoreLit=noEvent(if strength>0 and shore>0 and z<sea and z>sea-12 then 1 else 0);
  end BedZone;

  model Sediment "Wall projection, sand accumulated in the abyss and ripple hollows"
    input Real x,y,z,bx,by,nx,ny,nz;
    output Real sandU,sandV,rockU,rockV,rockW,weightX,weightY,weightZ;
    output Real grains,mineral,rippleHeight,grainDepth,daylight,shale;
  protected
    Real dx,dy,s,t,ripple,wall,norm,ledge,strata,attenuation;
    Ramp cliff(value=1-abs(nz),lower=0.12,upper=0.65);
    Ramp radius(value=sqrt((dx/8.5)^2+(dy/6.5)^2),lower=0.48,upper=1);
    Ramp rim(value=z,lower=-43,upper=-38);
    Ramp patches(value=0.5+0.18*sin(0.43*x+0.16*y+0.8*sin(0.35*y))+
      0.14*sin(0.32*y-0.52*x)+0.10*sin(0.76*x+0.40*y),lower=0.30,upper=0.75);
    Real deposit;
    SurfaceDetail.TextureNoise meander(x=0.65*s,y=0.65*t);
    Ramp current(value=meander.amplitude,lower=0.16,upper=0.77);
    Ramp grit(value=meander.amplitude,lower=0.47,upper=0.73);
    Ramp deep(value=-z,lower=15,upper=32);
    SurfaceDetail.TextureCloud ridges(x=x*0.7,y=y*0.7);
    SurfaceDetail.TextureCloud sand(x=x,y=y);
    SurfaceDetail.TextureCloud rock(x=0.78*(x+0.53*y),y=2*z);
  equation
    dx=x-bx;
    dy=y-by;
    s=0.88*(dx-0.48*(z+46))-0.475*dy;
    t=0.475*(dx-0.48*(z+46))+0.88*dy;
    deposit=(1-radius.fraction)*(1-rim.fraction);
    sandU=x/0.8+deposit*(s/1.35-dx/0.8+0.06*meander.amplitude);
    sandV=y/0.8+deposit*(t/1.35-dy/0.8+0.14*meander.amplitude);
    rockU=x/1.5;
    rockV=y/1.5;
    rockW=z/1.5;
    wall=cliff.fraction*(1-deposit);
    norm=max(1e-12,nx^4+ny^4+nz^4);
    weightX=noEvent(if wall>0.001 then wall*nx^4/norm else 0);
    weightY=noEvent(if wall>0.001 then wall*ny^4/norm else 0);
    weightZ=1-weightX-weightY;
    ripple=0.5+0.5*sin(19*t+6*meander.amplitude+0.9*sin(1.5*s+0.7*t));
    rippleHeight=0.011*ripple*ripple*current.fraction*deposit;
    grainDepth=0.0035+0.0075*deposit;
    grains=(1-wall)*(1-(1-deposit)*patches.fraction-deposit*(0.05+0.52*(1-ripple)*grit.fraction));
    mineral=1-wall-grains;
    ledge=sin(6*x+2.4*sin(0.81*y)+5*ridges.amplitude);
    strata=0.79+0.08*ledge+0.18*sand.amplitude;
    attenuation=1+deep.fraction*(-0.53+0.41*deposit);
    daylight=strata*attenuation;
    shale=wall*(0.75+0.38*rock.amplitude)*attenuation;
  end Sediment;

  model RockPlane "Triplanar material sample"
    input Real a,b,c,d,e,ax,bx,cx,dx,ex,ay,by,cy,dy,ey,u,v,w;
    output Real red,green,blue,height,roughness;
  equation
    red=a*w+ax*u+ay*v;
    green=b*w+bx*u+by*v;
    blue=c*w+cx*u+cy*v;
    height=d*w+dx*u+dy*v;
    roughness=e*w+ex*u+ey*v;
  end RockPlane;

  model DeepBed "Rock and sand reflectance and relief in metres"
    input Real sr,sg,sb,sh,ss,rr,rg,rb,rh,rs,grains,mineral,ripple,grainDepth,daylight,shale;
    output Real red,green,blue,relief,roughness;
  equation
    red=(sr*grains+rr*mineral)*daylight+rr*0.67*shale;
    green=(sg*grains+rg*mineral)*daylight+rg*0.72*shale;
    blue=(sb*grains+rb*mineral)*daylight+rb*0.70*shale;
    relief=ripple+grainDepth*sh*grains+0.019*rh*(1-grains);
    roughness=ss*grains+rs*(1-grains);
  end DeepBed;

  model BeachSite "Two-scale beach and exposed shelf, with vegetation above the splash zone"
    input Real x,y,z,sea;
    output Real sandU,sandV,detailU,detailV,reefU,reefV,rockU,rockV;
    output Real detail,dry,sunlit,wet,bedrock,granite,scrub,stratum;
  protected
    Real u,v,variation,east;
    SurfaceDetail.TextureNoise noise(x=x*0.32,y=y*0.32);
    SurfaceDetail.TextureNoise seam(x=x*0.45,y=y*0.45);
    SurfaceDetail.TextureCloud fault(x=u*0.36+0.55*variation,y=v*1.48+0.55*variation);
    Ramp fine(value=variation,lower=0.21,upper=0.78);
    Ramp sand(value=z-sea+0.22*(variation-0.5),lower=0.12,upper=0.52);
    Ramp submerged(value=sea-z,lower=0.04,upper=1.05);
    Ramp pocket(value=x+3*variation,lower=82,upper=90);
    Ramp span(value=abs(y-56)+2*variation,lower=12,upper=17);
    Ramp shelf(value=z,lower=-3.8,upper=-0.65);
    Ramp trees(value=z+0.85*(stratum-0.5),lower=0.52,upper=2.5);
    Ramp grove(value=variation,lower=0.23,upper=0.62);
  equation
    u=0.87*x+0.49*y;
    v=-0.49*x+0.87*y;
    variation=noise.amplitude;
    sandU=x*0.094+0.74;
    sandV=y*0.094+0.23;
    detailU=(0.78*x-0.626*y)*0.19+0.38;
    detailV=(0.626*x+0.78*y)*0.19+0.77;
    reefU=x*0.68;
    reefV=y*0.68;
    rockU=0.44*u+0.025*seam.amplitude;
    rockV=0.44*v+0.025*variation;
    detail=fine.fraction;
    dry=sand.fraction;
    wet=noEvent(if sea>z then 1 else 0);
    sunlit=0.65+0.35*dry+0.39*submerged.fraction;
    east=pocket.fraction*(1-span.fraction);
    bedrock=(1-east)*shelf.fraction;
    stratum=fault.amplitude;
    scrub=trees.fraction*grove.fraction;
    granite=(1-scrub)*(0.49+0.62*stratum+0.36*variation);
  end BeachSite;

  model PaleSand "Sand color and height sampled at two scales"
    input Real r,g,b,h,dr,dg,db,dh,detail,sunlit,ready;
    output Real red,green,blue,relief;
  equation
    red=((r+detail*(dr-r))*2.30*0.56+0.82*0.44)*sunlit;
    green=((g+detail*(dg-g))*2.14*0.56+0.74*0.44)*sunlit;
    blue=((b+detail*(db-b))*1.89*0.56+0.58*0.44)*sunlit;
    relief=0.017*(h+detail*(dh-h))*ready;
  end PaleSand;

  model Pavement "Submerged coral and rubble interrupt the wet sand"
    input Real x,y,z,sea,r,g,b,rr,rg,rb;
    output Real red,green,blue;
  protected
    Real beds,cover,ruffle,gain;
    SurfaceDetail.TextureCloud grain(x=x*1.23,y=y*1.23);
    SurfaceDetail.TextureCloud strata(x=x*0.20+2.4,y=y*0.20+0.38);
    SurfaceDetail.TextureNoise ripple(x=x*0.86,y=y*0.86);
    Ramp reef(value=beds,lower=0.43,upper=0.64);
    Ramp wet(value=sea-z,lower=0.42,upper=2.3);
  equation
    beds=strata.amplitude+0.44*(grain.amplitude-0.5);
    cover=reef.fraction*wet.fraction;
    ruffle=(1-cover)*(1+0.061*sin(32*y+4*ripple.amplitude+1.3*sin(2.1*x+0.68*y)));
    gain=0.80+0.43*grain.amplitude;
    red=(r*ruffle+rr*0.59*cover)*gain;
    green=(g*ruffle+rg*0.77*cover)*gain;
    blue=(b*ruffle+rb*0.65*cover)*gain;
  end Pavement;

  model ShoreBlend "Join the island strata, migrating waterline and surrounding seabed"
    input Real r,g,b,h,rough,tr,tg,tb,sr,sg,sb,sh,rr,rg,rb,fracture;
    input Real shore,ready,dry,bedrock,granite,scrub,stratum;
    output Real red,green,blue,relief,roughness;
  protected
    Real rock,trees,sand,a,c;
  equation
    rock=bedrock*(0.48+0.52*dry);
    trees=scrub*(0.46+0.84*stratum+0.6*fracture);
    sand=1-bedrock;
    a=shore*ready;
    c=shore-a;
    red=(1-shore)*r+c*tr+a*(sand*sr+rock*((0.11+rr*0.53)*0.96*granite+0.225*trees));
    green=(1-shore)*g+c*tg+a*(sand*sg+rock*((0.11+rg*0.53)*0.93*granite+0.242*trees));
    blue=(1-shore)*b+c*tb+a*(sand*sb+rock*((0.11+rb*0.53)*0.90*granite+0.106*trees));
    relief=(1-shore)*h+shore*(sand*sh+bedrock*(0.058*fracture+0.061*stratum));
    roughness=rough+a*(0.27+0.66*dry-rough);
  end ShoreBlend;
  annotation(Documentation(info="<html>
<p>For terrain sampling, <code>SurveyCell</code> distinguishes a north-first harbor grid from
an east-first island grid. Check the ordering before computing slopes with
<code>SurveyFacet</code>. Swapping axes rotates the visible surface normal.</p>
</html>"));
end HarborField;
