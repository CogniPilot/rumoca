within Rumoca.Rendering;
model LampProfile "Apparent size and intensity for directed runway, approach and street lights"
  input Real seconds, sunHeight, visibility, distance, side, power;
  input Real circuit "0 steady, 1 identifier, 2..6 sequenced, negative for urban lights";
  output Real diameter "Pixels at unit display scale";
  output Real radiance;
protected
  Real urban, steady, sequence, identification, chase, dusk, night, face, phase, pulse, gain, transmission, approach, oblique, spread;
equation
  dusk = max(0,min(1,(sunHeight+0.095)/0.16));
  night = 1-dusk*dusk*(3-2*dusk);
  face = max(0,min(1,0.5+side/0.12));
  phase = 2*seconds-noEvent(floor(2*seconds));
  urban = max(0,min(1,-circuit));
  steady = min(1,max(0,1-circuit));
  sequence = min(1,max(0,circuit-1));
  identification = max(0,min(1,(0.22-phase)*10));
  chase = max(0,min(1,(0.16-abs(phase-(circuit-2)*0.17-0.1))/0.09));
  pulse = steady+(1-steady-sequence)*identification+sequence*chase;
  gain = urban*night*night+(1-urban)*(0.105+0.895*night);
  transmission = exp(-2.8*distance/max(50,visibility));
  // The main lobe is aimed along the approach. Adjacent edge lights
  // should remain distinguishable even where the runway is foreshortened.
  approach = min(1,max(0,(side-0.21)/0.76));
  oblique = 0.105+0.895*approach^2*(3-2*approach);
  spread = 1/(1+(distance/1250)^2);
  // Preserve a small scatter footprint as the urban lamps become subpixel.
  // The lens power sets the halo radius and brightness together.
  diameter = (urban*(5.7+11/(1+distance/190))+
    (1-urban)*(2.9+3.2*spread+1110/(distance+64)))*sqrt(power);
  radiance = gain*face*face*(3-2*face)*power*pulse*transmission*
    (urban*(0.83+0.17*spread)+(1-urban)*oblique*(0.3+0.55*spread));

end LampProfile;
