within Rumoca.Rendering;
package CartonFinish "Kraft board, printing and the packing film across the lid"
  model StudioSheet "Coordinates in metres for the broad face, short ends and lid"
    input Real face,u,v,width,height,depth;
    output Real spanX,spanY,x,y,grainU,grainV;
  equation
    spanX=if noEvent(face<.5) then depth else width;
    spanY=if noEvent(face>=1.5 and face<2.5) then depth else height;
    x=(u-.5)*spanX;
    y=(v-.5)*spanY;
    grainU=x/.29+.5;
    grainV=y/.29+.5;
  end StudioSheet;

  model StudioPrint "Three views of each carton occupy one row of the atlas"
    input Real face,row,rows,u,v,x,y;
    output Real atlasU,atlasV,across;
  equation
    atlasU=(min(face,2)+u)/3;
    atlasV=(row+1-v)/rows;
    across=x+.002*y;
  end StudioPrint;

  model StudioTape "A 55 mm strip folds over the ends and bridges the lid joint"
    input Real face,u,v,x,y,spanX,spanY,across,pixel,footprint;
    output Real gain,shadow,tape,film,roughness,liner;
  protected
    Real top,cap,edge,weave,s,w,tail,scale,corrugation,ripple,ridge,flute;
    SurfaceDetail.Ramp ink(value=edge,lower=.001,upper=.005);
    SurfaceDetail.Ramp fold(value=spanY*.5-y,lower=.068,upper=.070);
    SurfaceDetail.Ramp strip(value=s,lower=.0275-w,upper=.0275+w);
    SurfaceDetail.Ramp split(value=abs(x),lower=.0006,upper=.0014+w);
    SurfaceDetail.Ramp line(value=abs(s-.0275),lower=.0004,upper=.0018+w);
    SurfaceDetail.Ramp paper(value=abs(v-.5),lower=.35,upper=.44);
  equation
    top=noEvent(if face>=1.5 and face<2.5 then 1 else 0);
    cap=noEvent(if face>=.5 and face<1.5 then 1 else 0);
    edge=min(max(0,.5-abs(u-.5))*spanX,max(0,.5-abs(v-.5))*spanY);
    gain=ink.fraction;
    weave=sin(910*across+sin(150*y));
    s=abs(across)+.00018*weave;
    w=max(.0002,pixel);
    tail=top+cap*(1-fold.fraction);
    tape=(1-strip.fraction)*tail;
    scale=min(1,.0023/max(.00001,footprint));
    corrugation=sin(960*x)*.012;
    shadow=1-(1-split.fraction)*.72*top*scale-.28*exp(-edge*430)*scale
      +(corrugation-.1*(1-line.fraction))*scale*tail;
    ripple=sin(180*y+sin(242*across));
    ridge=exp(-abs(across)*310);
    film=(.00015*ripple+.000035*weave-.00042*ridge)*scale;
    roughness=.18+.03*weave*scale;
    flute=.5+.5*cos(370*u+5*v);
    liner=(.12+.45*flute+.55*paper.fraction)*(1-.72*v);
  end StudioTape;

  model StudioInk "Printed outer face, exposed edge and corrugated liner"
    input Real face,r,g,b,inkR,inkG,inkB,gain,shadow,tape,liner,tapeRoughness;
    output Real red,green,blue,roughness;
  protected
    Real kraftR,kraftG,kraftB;
  equation
    kraftR=r*(1-gain+gain*(inkR^1.38*.96+.04))*shadow;
    kraftG=g*(1-gain+gain*(inkG^1.38*.96+.04))*shadow;
    kraftB=b*(1-gain+gain*(inkB^1.38*.96+.04))*shadow;
    red=noEvent(if face>3.5 then .38*liner elseif face>2.5 then .024 else kraftR+tape*(.025-.16*kraftR));
    green=noEvent(if face>3.5 then .19*liner elseif face>2.5 then .011 else kraftG+tape*(.025-.12*kraftG));
    blue=noEvent(if face>3.5 then .075*liner elseif face>2.5 then .006 else kraftB+tape*(.025-.09*kraftB));
    roughness=(1-tape)*(.89+.08*green)+tape*tapeRoughness;
  end StudioInk;

  model StudioFilm "Convert wrinkle height derivatives to tangent-plane slopes"
    input Real dx,dy,width,height,tape;
    output Real slopeX,slopeY,blend;
  equation
    slopeX=dx/max(.000001,width);
    slopeY=dy/max(.000001,height);
    blend=tape*.82;
  end StudioFilm;
end CartonFinish;
