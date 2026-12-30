within RumPakStd.Entities;
package GreatWhite "Lamnid swimmer with a laterally driven peduncle, compliant anterior spine and caudal foil, and paired pectorals"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>The reference shark is 4.8 m long and has a mass of 870 kg. A lateral
tail stroke drives the swimmer. The front of the body flexes, and the upper
and lower lobes of the tail lose effective lifting area separately as they
leave the water.</p>
<p>In <a href='modelica://RumPakStd.Entities.GreatWhite.Swim'>Swim</a>, leave <code>patrol</code> at 0 for manual control. Positive
<code>turn</code> steers to port and positive <code>pitch</code> raises the
snout. Compare <code>cadence</code> and <code>thrust</code> before and during
a <code>burst</code>. Set <code>patrol</code> to 1 to follow the automatic
routine, which targets a depth of 2 m.</p>
<p><a href='modelica://RumPakStd.Entities.GreatWhite.Plant'>Plant</a> estimates immersion from seven body sections. <a href='modelica://RumPakStd.Entities.GreatWhite.System'>System</a> samples
the horizontal current at the body and computes separate contact reactions
for the snout, trunk and tail.</p>
</html>"));
end GreatWhite;
