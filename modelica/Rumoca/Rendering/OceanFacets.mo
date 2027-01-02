// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package OceanFacets "Small wind-driven facet slopes independent of the displaced waterline"
  model FacetSeed "Two deterministic offsets at an integer triangular-lattice vertex"
    input Real x,y;
    output Real along,across;
  protected
    Real px,py,pz,a,b,c,mixTerm,hx,hy;
  equation
    px=x*.1031;
    py=y*.1030;
    pz=x*.0973;
    a=px-noEvent(floor(px));
    b=py-noEvent(floor(py));
    c=pz-noEvent(floor(pz));
    mixTerm=a*(b+33.33)+b*(c+33.33)+c*(a+33.33);
    hx=((a+mixTerm)+(b+mixTerm))*(c+mixTerm);
    hy=((a+mixTerm)+(c+mixTerm))*(b+mixTerm);
    along=hx-noEvent(floor(hx))-.5;
    across=hy-noEvent(floor(hy))-.5;
  end FacetSeed;

  model FacetLattice "Three lattice vertices and variance-normalized radial weights"
    input Real x,y;
    output Real ax,ay,bx,by,cx,cy,wa,wb,wc;
  protected
    Real skew,unskew,u,v,du,dv,ub,vb,uc,vc,ra,rb,rc,a,b,c,inverseLength;
  equation
    skew=x*.3660254+y*.3660254;
    ax=noEvent(floor(x+skew));
    ay=noEvent(floor(y+skew));
    unskew=ax*.21132487+ay*.21132487;
    u=x-ax+unskew;
    v=y-ay+unskew;
    du=noEvent(if u>v then 1 else 0);
    dv=1-du;
    bx=ax+du;
    by=ay+dv;
    cx=ax+1;
    cy=ay+1;
    ub=u-du+.21132487;
    vb=v-dv+.21132487;
    uc=u-.57735027;
    vc=v-.57735027;
    ra=max(0,.5-(u*u+v*v));
    rb=max(0,.5-(ub*ub+vb*vb));
    rc=max(0,.5-(uc*uc+vc*vc));
    a=ra*ra;
    b=rb*rb;
    c=rc*rc;
    inverseLength=1/sqrt(max(1e-20,a*a+b*b+c*c));
    wa=a*inverseLength;
    wb=b*inverseLength;
    wc=c*inverseLength;
  end FacetLattice;

  model FacetBlend "Blend the three independent slopes once per sample"
    input Real ax,ay,bx,by,cx,cy,wa,wb,wc;
    output Real along,across;
  equation
    along=wa*ax+wb*bx+wc*cx;
    across=wa*ay+wb*by+wc*cy;
  end FacetBlend;

  model FacetNoise "One continuous slope field for whitecap transport and microfacets"
    input Real x,y;
    output Real along,across;
  protected
    FacetLattice cell(x=x,y=y);
    FacetSeed a(x=cell.ax,y=cell.ay),b(x=cell.bx,y=cell.by),c(x=cell.cx,y=cell.cy);
    FacetBlend blend(ax=a.along,ay=a.across,bx=b.along,by=b.across,cx=c.along,cy=c.across,
      wa=cell.wa,wb=cell.wb,wc=cell.wc);
  equation
    along=blend.along;
    across=blend.across;
  end FacetNoise;

  model RippleAdvection "Translate along the reference wind without shearing the local gust field"
    input Real x,y,referenceWind,clock_s;
    output Real along,across,warpX,warpY;
  equation
    along=x-.025*referenceWind*clock_s;
    across=.44*y;
    warpX=2.1*along;
    warpY=2.1*across;
  end RippleAdvection;

  model RippleWarp "Estimate the pixel footprint before perturbing the first octave"
    input Real along,across,warpX,warpY,dxX,dxY,dyX,dyY;
    output Real x,y,pixel,scale;
  protected
    FacetNoise warp(x=warpX,y=warpY);
  equation
    x=along+.085*warp.along;
    y=across+.085*warp.across;
    pixel=sqrt(max(dxX*dxX+dxY*dxY,dyX*dyX+dyY*dyY));
    scale=4.2;
  end RippleWarp;

  model RippleOctave "Filter unresolved wavelengths and rotate the following spatial band"
    input Real x,y,scale,weight,pixel,priorX,priorY;
    output Real along,across,nextX,nextY,nextScale,nextWeight;
  protected
    FacetNoise slope(x=x*scale,y=y*scale);
    SurfaceDetail.Ramp cutoff(value=scale*pixel,lower=.24,upper=.95);
    Real gain;
  equation
    gain=weight*(1-cutoff.fraction);
    along=priorX+gain*slope.along;
    across=priorY+gain*slope.across;
    nextX=.8*x-.6*y;
    nextY=.6*x+.8*y;
    nextScale=2.13*scale;
    nextWeight=.68*weight;
  end RippleOctave;

  model WindFacets "Four wind-aligned ripple bands filtered at the projected pixel footprint"
    input Real along,across,warpX,warpY,dxX,dxY,dyX,dyY,speed;
    output Real slopeX,slopeY;
  protected
    RippleWarp start(along=along,across=across,warpX=warpX,warpY=warpY,dxX=dxX,dxY=dxY,dyX=dyX,dyY=dyY);
    RippleOctave a(x=start.x,y=start.y,scale=start.scale,weight=1,pixel=start.pixel,priorX=0,priorY=0);
    RippleOctave b(x=a.nextX,y=a.nextY,scale=a.nextScale,weight=a.nextWeight,
      pixel=start.pixel,priorX=a.along,priorY=a.across);
    RippleOctave c(x=b.nextX,y=b.nextY,scale=b.nextScale,weight=b.nextWeight,
      pixel=start.pixel,priorX=b.along,priorY=b.across);
    RippleOctave d(x=c.nextX,y=c.nextY,scale=c.nextScale,weight=c.nextWeight,
      pixel=start.pixel,priorX=c.along,priorY=c.across);
    SurfaceDetail.Ramp gust(value=speed,lower=.4,upper=8);
  equation
    slopeX=.076*d.along*gust.fraction;
    slopeY=.047*d.across*gust.fraction;
  end WindFacets;
  annotation(Documentation(info="<html>
<p>Use the integer lattice coordinates in <code>FacetSeed</code> to reproduce the same two
offsets at a shared vertex. These fine slopes affect reflected light independently of the
height used for the waterline.</p>
</html>"));
end OceanFacets;
