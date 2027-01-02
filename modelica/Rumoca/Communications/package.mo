// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Communications "Complex-baseband channel models and signal processing"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.Communications.channelFrequencyResponse\">channelFrequencyResponse</a>
to convert sampled path gains and delays into one complex pair per subcarrier. The columns
hold real and imaginary parts. With zero frequency and time offsets the response is the sum of
all valid gains.</p>
</html>"));
end Communications;
