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
  equation
    x=along+.085*warpX;
    y=across+.085*warpY;
    pixel=sqrt(max(dxX*dxX+dxY*dxY,dyX*dyX+dyY*dyY));
    scale=4.2;
  end RippleWarp;

  model RippleOctave "Filter unresolved wavelengths and rotate the following spatial band"
    input Real x,y,scale,weight,pixel;
    output Real u,v,gain,nextX,nextY,nextScale,nextWeight;
  protected
    SurfaceDetail.Ramp cutoff(value=scale*pixel,lower=.24,upper=.95);
  equation
    u=x*scale;
    v=y*scale;
    gain=weight*(1-cutoff.fraction);
    nextX=.8*x-.6*y;
    nextY=.6*x+.8*y;
    nextScale=2.13*scale;
    nextWeight=.68*weight;
  end RippleOctave;

  model RippleSample "Accumulate the visible part of one spatial band"
    input Real priorX,priorY,x,y,gain;
    output Real along,across;
  equation
    along=priorX+gain*x;
    across=priorY+gain*y;
  end RippleSample;

  model RippleSlope "Anisotropic roughness driven by the measured local wind speed"
    input Real x,y,speed;
    output Real along,across;
  protected
    SurfaceDetail.Ramp gust(value=speed,lower=.4,upper=8);
  equation
    along=.076*x*gust.fraction;
    across=.047*y*gust.fraction;
  end RippleSlope;
end OceanFacets;
