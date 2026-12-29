within Rumoca.Rendering;
model StarPixel "A stellar point observed through the atmosphere on a linear image sensor"
  input Real distanceSquared "Squared angular displacement in pixel units";
  input Real flux "Relative Johnson V flux at the top of the atmosphere";
  input Real hip "Hipparcos identifier, zero for a planet";
  input Real clock_s "Seconds into the 120 s scintillation loop";
  input Real elevationSine, solarSine, height_m;
  input Real haze "Excess aerosol extinction, magnitudes at zenith";
  output Real weight "Response per unit of incident flux";
  output Real redGain, blueGain, transmission;
protected
  Real air, mass, optical, observed;
  Real phase, seed, lowSky, slow, rapid, variation, starGain;
  Real twilightGain, twilight, limit, visible, fraction, core, halo;
equation
  air=exp(-max(0,height_m)/8000);
  mass=air/sqrt(0.0025+max(0,elevationSine)*max(0,elevationSine));
  optical=mass*(0.16+max(0,haze));
  transmission=exp(-0.4*log(10)*optical);
  redGain=exp(0.11*optical);
  blueGain=exp(-0.28*optical);
  observed=transmission*flux;
  // Short exposures resolve faster scintillation. The component frequencies
  // complete integer cycles at the wrap, with independent phase by source.
  seed=hip*0.61803398875-noEvent(floor(hip*0.61803398875));
  phase=2*(2*asin(1.0))*clock_s/120;
  lowSky=1-min(1,max(0,elevationSine));
  slow=0.58*sin((47+noEvent(floor(29*seed)))*phase+6.283185*seed)
    +0.42*sin((83+noEvent(floor(43*seed)))*phase+43.982297*seed);
  rapid=sin((217+noEvent(floor(97*seed)))*phase+81.68141*seed);
  variation=(0.62+0.32*lowSky)*slow+(0.38-0.32*lowSky)*rapid;
  starGain=1+min(1,abs(hip))*min(0.48,0.22*(1+2.5*lowSky))*air*variation;
  // Smooth contrast loss as the Sun rises. The limiting flux acts on each
  // source individually, before scintillation and the optical response.
  twilight=min(1,max(-0.55,(0.043-solarSine)/0.27));
  twilightGain=twilight*(1.55-0.55*twilight);
  limit=-0.9+7.7*twilightGain+1.7*(1-air);
  fraction=min(1,max(0,(log(max(1e-12,observed))/log(10)*2.5+limit+0.9)/1.8));
  visible=fraction*fraction*(3-2*fraction);
  core=exp(-1.88*distanceSquared);
  halo=0.029*exp(-0.32*distanceSquared)+0.0016*exp(-0.082*distanceSquared);
  weight=7.5*visible*transmission*starGain*(core+halo);
end StarPixel;
