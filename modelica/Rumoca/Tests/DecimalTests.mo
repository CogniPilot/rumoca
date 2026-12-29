within Rumoca.Tests;
model DecimalTests "Decimal tokens and nearest-even binary64 rounding"
  import B=Rumoca.IO.Bytes;
  import T=Rumoca.IO.Text;

  function exact
    input Integer bytes[:];
    input Real expected;
    output Boolean ok;
  protected
    Real value;
    Integer next;
  algorithm
    (next,value):=T.scanReal(bytes);
    ok:=next==size(bytes,1)+1 and value==expected;
  end exact;

  function fails
    input Integer bytes[:];
    input Boolean unsigned=false;
    output Boolean ok;
  protected
    Integer next;
    Real value;
  algorithm
    (next,value):=T.scanReal(bytes,unsigned=unsigned);
    ok:=next==1 and value==0.0;
  end fails;

  function checkExponentEnd
    input Integer bytes[:];
    output Boolean ok;
  protected
    Integer next;
    Real value;
  algorithm
    (next,value):=T.scanReal(bytes,2,endIndex=4);
    assert(next==5 and value==1.5,"Exponent started outside the range");
    (next,value):=T.scanReal(bytes,2,endIndex=6);
    assert(next==2 and value==0.0,"Incomplete exponent consumed a digit");
    (next,value):=T.scanReal(bytes,2,endIndex=7);
    ok:=next==8 and value==150.0;
  end checkExponentEnd;

  Integer nextIndex;
  Real number;
protected
  constant Integer delimited[:]=B.asciiOctets(", -1.25e2;");
  constant Integer tenth[:]=B.asciiOctets("0.1");
  constant Integer leadingPoint[:]=B.asciiOctets(" .5");
  constant Integer trailingPoint[:]=B.asciiOctets("+7.");
  constant Integer negativePower[:]=B.asciiOctets("5E-2");
  constant Integer positivePower[:]=B.asciiOctets("1e+22");
  constant Integer noExponent[:]=B.asciiOctets(" 1.e+");
  constant Integer noMantissa[:]=B.asciiOctets(" e2");
  constant Integer justPoint[:]=B.asciiOctets(".");
  constant Integer signedToken[:]=B.asciiOctets("+2");
  constant Integer evenBelow[:]=B.asciiOctets("9007199254740993");
  constant Integer evenAbove[:]=B.asciiOctets("9007199254740995");
  constant Integer halfway[:]=B.asciiOctets("1.00000000000000011102230246251565404236316680908203125");
  constant Integer aboveHalf[:]=B.asciiOctets("1.00000000000000011102230246251565404236316680908203126");
  constant Integer smallest[:]=B.asciiOctets("4.94e-324");
  constant Integer underflow[:]=B.asciiOctets("1e-999999999999");
  constant Integer largeZero[:]=B.asciiOctets("0e999999999999");
  constant Integer overflow[:]=B.asciiOctets("1.8e308");
  constant Integer largePower[:]=B.asciiOctets("1e999999999999");
equation
  (nextIndex,number)=T.scanReal(delimited,2);
initial algorithm
  assert(nextIndex==10 and abs(number+125.0)<1e-15,"Delimiter or start index");
  assert(checkExponentEnd({44,49,46,53,69,43,50,49}),"Exponent crossed the boundary");
  assert(exact(tenth,0.1) and exact(leadingPoint,0.5) and exact(trailingPoint,7.0),"Fractional syntax");
  assert(exact(negativePower,0.05) and exact(positivePower,1e22),"Signed exponents");
  assert(fails(noExponent) and fails(noMantissa) and fails(justPoint) and fails(signedToken,true),"Invalid token advanced");
  assert(exact(evenBelow,9007199254740992.0),"Even lower neighbor");
  assert(exact(evenAbove,9007199254740996.0),"Even upper neighbor");
  assert(exact(halfway,1.0),"Exact halfway case");
  assert(exact(aboveHalf,1.0+2.0^(-52)),"Just above halfway");
  assert(exact(smallest,2.0^(-1022)/4503599627370496.0),"Least positive subnormal");
  assert(exact(underflow,0.0) and exact(largeZero,0.0),"Large exponents");
  assert(fails(overflow) and fails(largePower),"A finite result was required");
end DecimalTests;
