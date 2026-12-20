within Rumoca.FFT;
function factors "Stage radices of a mixed-radix transform of length n"
  input Integer n(min=1) "Transform length";
  output Integer radix[32] "Stage radices in stage order; unused entries are 1";
  output Integer stages "Number of stages; zero when n = 1";
protected
  Integer remaining;
  Integer candidate;
algorithm
  radix := fill(1, 32);
  stages := 0;
  remaining := n;
  // Radix 4 first, then 2, 3 and 5, then odd primes from 7: every stage
  // radix divides the length, and their product is n.
  while mod(remaining, 4) == 0 loop
    stages := stages + 1;
    radix[stages] := 4;
    remaining := div(remaining, 4);
  end while;
  while mod(remaining, 2) == 0 loop
    stages := stages + 1;
    radix[stages] := 2;
    remaining := div(remaining, 2);
  end while;
  while mod(remaining, 3) == 0 loop
    stages := stages + 1;
    radix[stages] := 3;
    remaining := div(remaining, 3);
  end while;
  while mod(remaining, 5) == 0 loop
    stages := stages + 1;
    radix[stages] := 5;
    remaining := div(remaining, 5);
  end while;
  candidate := 7;
  while remaining > 1 loop
    if candidate*candidate > remaining then
      candidate := remaining;
    end if;
    while mod(remaining, candidate) == 0 loop
      stages := stages + 1;
      radix[stages] := candidate;
      remaining := div(remaining, candidate);
    end while;
    candidate := candidate + 2;
  end while;
  annotation(Documentation(info = "<html>
<p>Splits <code>n</code> into the stage radices of
<a href=\"modelica://Rumoca.FFT.complexForward\">complexForward</a>: as many
4s as divide <code>n</code>, then 2, 3 and 5, then odd primes in increasing
order. A length below 2<sup>32</sup> needs at most 31 stages.</p>
</html>"));
end factors;
