within Rumoca.MathUtilities;
function hashAP "Signed 32-bit AP hash for reproducible seeds from an octet vector"
  input Integer octets[:] "Unsigned octets in source order";
  output Integer hash;
protected
  function xor32 "Exclusive or of the low 32 bits of nonnegative whole numbers"
    input Real a;
    input Real b;
    output Real bits;
  protected
    Real weight;
  algorithm
    bits := 0.0;
    weight := 1.0;
    for k in 1:32 loop
      if mod(floor(a/weight) + floor(b/weight), 2.0) == 1.0 then
        bits := bits + weight;
      end if;
      weight := 2.0*weight;
    end for;
  end xor32;
  // Binary64 represents every intermediate exactly, including the 11-bit shift.
  Real h;
  Real mix;
algorithm
  h := 2863311530.0;
  for i in 1:size(octets, 1) loop
    assert(octets[i] >= 0 and octets[i] <= 255, "Expected an unsigned octet");
    if mod(i, 2) == 1 then
      mix := xor32(128.0*h, octets[i]*floor(h/8.0));
    else
      mix := 4294967295.0 - mod(2048.0*h + xor32(octets[i], floor(h/32.0)), 4294967296.0);
    end if;
    h := xor32(h, mix);
  end for;
  hash := integer(if h >= 2147483648.0 then h - 4294967296.0 else h);
  annotation(Documentation(info="<html>
<p>Supply each byte as an integer from 0 through 255 in source order. To reproduce a seed
from text, use the same encoding and byte order across runs. The result is signed and
may be negative.</p>
</html>"));
end hashAP;
