within Rumoca.Rendering;
package MarineFinish "Surface finishes for marine fabrics, the towing basin and diver"
  model DenticleColor "Color variation at the scale of shark skin denticles"
    input Real baseR,baseG,baseB,detailR,detailG,detailB;
    output Real red,green,blue;
  equation
    red=baseR*(0.92+0.28*detailR);
    green=baseG*(0.92+0.28*detailG);
    blue=baseB*(0.92+0.28*detailB);
  end DenticleColor;

  model WreckLayer "Opacity of the resolved hull image over the unobstructed dive"
    input Real transparency;
    output Real opacity;
  equation
    opacity=1-transparency;
  end WreckLayer;

  model BeaconState "Lighthouse sweep, dusk switch and flash toward the observer"
    input Real seconds,sunUp,eyeX,eyeY,east,north;
    output Real angle,dx,dy,dz,beam,porch,visible,strength;
    output Real lensR,lensG,lensB,lightR,lightG,lightB;
  protected
    SurfaceDetail.Ramp dawn(value=sunUp,lower=-0.10,upper=0.06);
    Real dark,bearing,alignment,lobe,flash;
  equation
    dark=1-dawn.fraction;
    angle=seconds*3.141592653589793/5;
    dx=cos(angle);
    dy=sin(angle);
    dz=-0.07;
    bearing=atan2(eyeY-north,eyeX-east);
    alignment=max(0,cos(bearing-angle));
    lobe=alignment^16;
    flash=lobe^7;
    beam=dark*720;
    porch=dark*4.6;
    visible=noEvent(if dark>0.001 then 1 else 0);
    strength=dark*(0.22+0.4*flash);
    lensR=0.34+dark*(1.5+12*flash);
    lensG=0.83*lensR;
    lensB=0.52*lensR;
    lightR=2*dark;
    lightG=0.54*lightR;
    lightB=0.21*lightR;
  end BeaconState;

  model BeaconPaint "Straight-alpha presentation of the common additive beacon radiance"
    input Real axial,side,strength;
    output Real red,green,blue,alpha;
  protected
    RasterMaterial.BeaconHaze tint(axial=0,side=0,power=1);
    RasterMaterial.BeaconHaze beam(axial=axial,side=side,power=strength);
  equation
    red=tint.red;
    green=tint.green;
    blue=tint.blue;
    alpha=beam.red;
  end BeaconPaint;

  model FlagBacklight "Sunlight transmitted through thin nylon, folded hems and the reinforced hoist"
    input Real u,v,nx,ny,nz,sunX,sunY,sunZ,metalness;
    input Real sunR,sunG,sunB,clothR,clothG,clothB;
    output Real red,green,blue;
  protected
    Real cosine,edge,phase,transmission;
  equation
    cosine=max(0,-(nx*sunX+ny*sunY+nz*sunZ));
    edge=min(min(u-0.054,1-u),min(v,1-v)-0.023);
    phase=min(1,max(0,edge/0.007));
    transmission=cosine*(1-metalness)*(0.18+0.82*phase*phase*(3-2*phase));
    red=sunR*transmission*clothR*0.14;
    green=sunG*transmission*clothG*0.24;
    blue=sunB*transmission*clothB*0.16;
  end FlagBacklight;

  model SailStripe "Pressure tap rows measured above the wind tunnel deck"
    input Real z(unit="m");
    input Real row1(unit="mm"),row2(unit="mm"),row3(unit="mm"),row4(unit="mm");
    output Real reflectance;
  protected
    Real heightMm,distanceMm,phase;
  equation
    heightMm=(z-0.6)*1000;
    distanceMm=min(min(abs(heightMm-row1),abs(heightMm-row2)),min(abs(heightMm-row3),abs(heightMm-row4)));
    phase=min(1,max(0,(distanceMm-13)/6));
    reflectance=0.30+0.70*phase*phase*(3-2*phase);
  end SailStripe;

  model MarineView "View incidence and mirror direction in camera coordinates"
    input Real viewX,viewY,viewZ,nx,ny,nz;
    output Real x,y,z,facing;
  protected
    Real magnitude,ex,ey,ez;
  equation
    magnitude=sqrt(max(1e-16,viewX*viewX+viewY*viewY+viewZ*viewZ));
    ex=viewX/magnitude;
    ey=viewY/magnitude;
    ez=viewZ/magnitude;
    facing=ex*nx+ey*ny+ez*nz;
    x=2*facing*nx-ex;
    y=2*facing*ny-ey;
    z=2*facing*nz-ez;
  end MarineView;

  model PoolNormal "Tilt the flooded compartment normal along the local panel tangents"
    input Real nx,ny,nz,dx,dy,xx,xy,xz,yx,yy,yz;
    output Real x,y,z;
  protected
    Real a,b,c,magnitude;
  equation
    a=nx+dx*xx+dy*yx;
    b=ny+dx*xy+dy*yy;
    c=nz+dx*xz+dy*yz;
    magnitude=sqrt(max(1e-16,a*a+b*b+c*c));
    x=a/magnitude;
    y=b/magnitude;
    z=c/magnitude;
  end PoolNormal;

  model MarineScan "Height in the reveal volume along the commanded scan axis"
    input Real x,y,z,axisX,axisY,axisZ;
    output Real level;
  equation
    level=x*axisX+y*axisY+z*axisZ;
  end MarineScan;

  model MarineBody "Ship coordinates of a Y-up source mesh or a panel already in ship axes"
    input Real x,y,z,yUp;
    output Real ahead,port,up;
  equation
    ahead=x;
    port=if noEvent(yUp>0) then -z else y;
    up=if noEvent(yUp>0) then y else z;
  end MarineBody;

  model RegulatorBubble "Transparent center and bright rim of a breath bubble"
    input Real opacity,viewX,viewY,viewZ,normalX,normalY,normalZ;
    output Real alpha;
  protected
    MarineView view(viewX=viewX,viewY=viewY,viewZ=viewZ,nx=normalX,ny=normalY,nz=normalZ);
    Real rim;
  equation
    rim=max(0,1-abs(view.facing));
    alpha=opacity*(.15+.85*rim^1.45);
  end RegulatorBubble;

  model BasinTile "Repeat a finish in metres on a metric mesh, a unit box or a unit cylinder"
    input Real pitch,box,tube,normalX,normalY,xx,xy,xz,yx,yy,yz,zx,zy,zz;
    output Real repeatU,repeatV;
  protected
    Real spanU,spanV,width,height,depth;
  equation
    width=sqrt(xx*xx+xy*xy+xz*xz);
    height=sqrt(yx*yx+yy*yy+yz*yz);
    depth=sqrt(zx*zx+zy*zy+zz*zz);
    spanU=if noEvent(box>0) then (if noEvent(abs(normalX)>.5) then depth else width)
          elseif noEvent(tube>0) then (if noEvent(abs(normalY)>.5) then width else 3.141593*width)
          else 1;
    spanV=if noEvent(box>0) then (if noEvent(abs(normalX)>.5) then height elseif noEvent(abs(normalY)>.5) then depth else height)
          elseif noEvent(tube>0) then (if noEvent(abs(normalY)>.5) then depth else height)
          else 1;
    repeatU=spanU/pitch;
    repeatV=spanV/pitch;
  end BasinTile;

  model BasinUV "Tile each texture after its own sampler transform"
    input Real u,v,repeatU,repeatV;
    output Real x,y;
  equation
    x=u*repeatU;
    y=v*repeatV;
  end BasinUV;

  model BasinVolume "World position in the hall's trilinear fixture lookup"
    input Real x,y,z,minX,minY,minZ,rangeX,rangeY,rangeZ;
    output Real u,v,w;
  equation
    u=(x-minX)/rangeX;
    v=(y-minY)/rangeY;
    w=(z-minZ)/rangeZ;
  end BasinVolume;

  model BasinDiffuse "Decode the direction-weighted wall wash and reject points above or below the hall"
    input Real v,red,green,blue,alpha,peak,normalX,normalY,normalZ;
    input Real diffuseR,diffuseG,diffuseB;
    output Real r,g,b;
  protected
    Real incidence,irradiance;
  equation
    incidence=((red*255-128)*normalX+(green*255-128)*normalY+(blue*255-128)*normalZ)/127;
    irradiance=if noEvent(v>=0 and v<=1) then peak*alpha*(.14+.86*max(0,incidence)) else 0;
    r=irradiance*diffuseR;
    g=irradiance*diffuseG;
    b=irradiance*diffuseB;
  end BasinDiffuse;
  annotation(Documentation(info="<html>
<p><code>DenticleColor</code> modulates each base channel independently. A detail value of
zero gives 0.92 times the base value, while one gives 1.20 times the base. Bright input colors
can therefore exceed one.</p>
</html>"));
end MarineFinish;
