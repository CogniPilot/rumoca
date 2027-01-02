within Rumoca.Rendering;
package SeaGlint "Sunlight reflected and masked by the ocean surface"
  constant Real waterIndex=1.333 "Refractive index relative to air";

  model WaterOptics "Index used by both refracted rays and their Fresnel weights"
    output Real indexWater;
  equation
    indexWater=waterIndex;
  end WaterOptics;

  model Dielectric "Unpolarized Fresnel reflection at either face of a dielectric"
    input Real cosine,eta;
    output Real reflected;
  protected
    Real transmittedSquared,t,s,p;
  equation
    transmittedSquared=1-(1-cosine*cosine)/(eta*eta);
    t=sqrt(max(0,transmittedSquared));
    s=(cosine-eta*t)/max(1e-12,cosine+eta*t);
    p=(eta*cosine-t)/max(1e-12,eta*cosine+t);
    reflected=noEvent(if transmittedSquared<=0 then 1 else 0.5*(s*s+p*p));
  end Dielectric;

  model SunGlint "GGX normal distribution with height-correlated Smith masking"
    input Real nx,ny,nz,eyeX,eyeY,eyeZ,sunX,sunY,sunZ,slopeVariance;
    output Real intensity;
  protected
    Real lightCos,viewCos,lightWidth,viewWidth,lightVisible,viewVisible,nl,nv;
    Real hx,hy,hz,lengthH,nh,vh,q,distribution,visibility;
    Dielectric interfaceLight(cosine=vh,eta=waterIndex);
  equation
    lightCos=nx*sunX+ny*sunY+nz*sunZ;
    viewCos=nx*eyeX+ny*eyeY+nz*eyeZ;
    lightWidth=sqrt(max(1e-24,lightCos*lightCos+0.5*slopeVariance));
    viewWidth=sqrt(max(1e-24,viewCos*viewCos+0.5*slopeVariance));
    lightVisible=0.5+0.5*lightCos/lightWidth;
    viewVisible=0.5+0.5*viewCos/viewWidth;
    nl=0.5*(lightCos+lightWidth);
    nv=0.5*(viewCos+viewWidth);
    hx=sunX+eyeX;
    hy=sunY+eyeY;
    hz=sunZ+eyeZ;
    lengthH=max(1e-12,sqrt(hx*hx+hy*hy+hz*hz));
    nh=max(0,(nx*hx+ny*hy+nz*hz)/lengthH);
    vh=min(1,max(0,(eyeX*hx+eyeY*hy+eyeZ*hz)/lengthH));
    q=1+(slopeVariance-1)*nh*nh;
    distribution=slopeVariance/max(1e-24,3.14159265*q*q);
    visibility=0.5/max(1e-12,nl*sqrt(slopeVariance+(1-slopeVariance)*nv*nv)
      +nv*sqrt(slopeVariance+(1-slopeVariance)*nl*nl));
    intensity=noEvent(if sunZ<=0 then 0 else
      interfaceLight.reflected*distribution*visibility*nl*lightVisible*viewVisible);
  end SunGlint;

  model HarborFootprint "Depth bias and edge fade on the harbour's projected sun map"
    input Real x,y,z,texel;
    output Real depth,weight,u0,u1,u2,v0,v1,v2,unshadowed;
  protected
    Real edge,spacing;
    SurfaceDetail.Ramp fade(value=edge,lower=0.002,upper=0.085);
  equation
    edge=min(min(x,1-x),min(y,1-y));
    depth=z-0.00025;
    weight=noEvent(if texel<=0 or z<=0 or z>=1 then 0 else fade.fraction);
    spacing=1.45*texel;
    u0=x-spacing;
    u1=x;
    u2=x+spacing;
    v0=y-spacing;
    v1=y;
    v2=y+spacing;
    unshadowed=1;
  end HarborFootprint;

  model HarborRow "Count visible taps at the biased receiver depth"
    input Real depth,left,center,right;
    output Real visible;
  equation
    // Keep the tap masks and their sum in the material's Real output domain.
    visible=noEvent(if left>=depth then 1.0 else 0.0)
      +noEvent(if center>=depth then 1.0 else 0.0)
      +noEvent(if right>=depth then 1.0 else 0.0);
  end HarborRow;

  model HarborVisibility "Fraction of the sun visible over the three by three footprint"
    input Real depth,weight,a0,a1,a2,b0,b1,b2,c0,c1,c2;
    output Real visibility;
  protected
    HarborRow a(depth=depth,left=a0,center=a1,right=a2);
    HarborRow b(depth=depth,left=b0,center=b1,right=b2);
    HarborRow c(depth=depth,left=c0,center=c1,right=c2);
  equation
    visibility=(1-weight)+weight*((a.visible+b.visible+c.visible)/9);
  end HarborVisibility;
  annotation(Documentation(info="<html>
<p>The water index relative to air is 1.333. Use the same value for refraction and the
unpolarized Fresnel reflection in <code>Dielectric</code> when comparing glints at different
viewing angles.</p>
</html>"));
end SeaGlint;
