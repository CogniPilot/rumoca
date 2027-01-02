within Rumoca.FFT;
function bitReversedIndex "One-based index in a radix-2 bit-reversed permutation"
  input Integer index(min=1);
  input Integer length(min=1) "Power-of-two transform length";
  output Integer reversed;
protected
  Integer bits;
  Integer remaining;
algorithm
  bits := index - 1;
  remaining := length;
  reversed := 0;
  while remaining > 1 loop
    reversed := 2*reversed + mod(bits, 2);
    bits := div(bits, 2);
    remaining := div(remaining, 2);
  end while;
  reversed := 1 + reversed;
  annotation(Documentation(info="<html>
<p>Pass a one-based index from 1 through the power-of-two length. The permutation
reverses the bits of the corresponding zero-based index and adds one again. For length
4 the indices map to {1,3,2,4}.</p>
</html>"));
end bitReversedIndex;
