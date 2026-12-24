// SPDX-License-Identifier: Apache-2.0
within Rumoca.Communications;
function channelFrequencyResponse "Coherent OFDM channel response from one sampled link"
  input Boolean valid[:] "One bit per path slot";
  input Real delay[size(valid,1)](each unit="s") "Absolute path delays";
  input Real doppler[size(valid,1)](each unit="Hz") "Path Doppler shifts at the sample";
  input Real gain[size(valid,1),2] "Complex baseband gains at the carrier and sample time";
  input Real subcarrierOffset[:](each unit="Hz") "Subcarrier frequencies relative to the carrier";
  input Real timeOffset(unit="s")=0 "Relative to the path sample, before tracing the scene again";
  output Real response[size(subcarrierOffset,1),2] "Real and imaginary channel response";
protected
  constant Real twoPi=2*Modelica.Constants.pi;
  Real phase,cosine,sine;
algorithm
  response:=zeros(size(subcarrierOffset,1),2);
  for path in 1:size(valid,1) loop
    if valid[path] then
      for k in 1:size(subcarrierOffset,1) loop
        phase:=twoPi*(doppler[path]*timeOffset-subcarrierOffset[k]*delay[path]);
        cosine:=cos(phase);
        sine:=sin(phase);
        response[k,1]:=response[k,1]+gain[path,1]*cosine-gain[path,2]*sine;
        response[k,2]:=response[k,2]+gain[path,1]*sine+gain[path,2]*cosine;
      end for;
    end if;
  end for;
  annotation(Documentation(info="<html>
<p>Sum the complex path contributions at each subcarrier, using the absolute
delay for the subcarrier phase and the path Doppler for the time offset.
The input gains already include the carrier phase. Keep the time offset
within the interval over which the sampled delays and Dopplers describe the
link. Masked slots contribute zero.</p>
</html>"));
end channelFrequencyResponse;
