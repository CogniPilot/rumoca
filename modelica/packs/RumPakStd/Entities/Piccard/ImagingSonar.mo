within RumPakStd.Entities.Piccard;
package ImagingSonar "Piccard transducer and harbor scene sampling"
  extends Rumoca.Marine.Sensors.ImagingSonar;
  constant Real mount[3]={.60,0,.02};
  function ping "Sample the connected scene and form the acoustic image"
    input Rumoca.Marine.Sensors.BeamRange beamRange;
    input Real t,pos[3],T[3,3];
    output Real intensity[bearings,32] "Four unsigned 8-bit range cells per word, near cell first";
    output Real profile[49] "Dominant echo slant range per navigation bearing; zero is no detection";
  protected
    Real origin[3],samples[bearings,verticalSamples];
  algorithm
    origin:=pos+transpose(T)*mount;
    for b in 1:bearings loop
      for j in 1:verticalSamples loop
        samples[b,j]:=beamRange(origin,transpose(T)*rayDirection(b,j),rangeMax+.5);
      end for;
    end for;
    (intensity,profile):=formEcho(t,pos,T,samples,mount,-13.68);
  end ping;
end ImagingSonar;
