within Rumoca.Tests;
model TextTests "One-based line and token boundaries, including failed scans"
  import T=Rumoca.IO.Text;

  function checkLines "Check empty lines and an unterminated last line"
    input Integer bytes[:];
    output Boolean ok;
  protected
    Integer first,n;
    Boolean eof;
  algorithm
    (first,n,eof):=T.lineRange(bytes,2);
    assert(not eof and first==4 and n==0,"Empty line mistaken for end of file");
    (first,n,eof):=T.lineRange(bytes,3);
    assert(not eof and first==5 and n==2,"Missing unterminated final line");
    (first,n,eof):=T.lineRange(bytes,1);
    assert(not eof and first==1 and n==2,"Repeated line read changed byte coordinates");
    (first,n,eof):=T.lineRange(bytes,4);
    ok:=eof and n==0;
    annotation(Documentation(info="<html>
<p>The six-byte fixture contains AB, an empty line and a final CD without a line feed. The
blank line starts at 4. The last line starts at 5 and has length 2.</p>
</html>"));
  end checkLines;

  function checkLineScans "Limit numeric scans to one line at a time"
    input Integer bytes[:];
    output Boolean ok=true;
  protected
    Integer first,n,nextIndex,value;
    Boolean eof;
  algorithm
    for line in 1:4 loop
      (first,n,eof):=T.lineRange(bytes,line);
      assert(not eof,"Expected four lines");
      (nextIndex,value):=T.scanInteger(bytes,first,endIndex=first+n-1);
      if line==2 or line==3 then
        assert(nextIndex==first and value==0,"Scan crossed a blank line");
      else
        ok:=ok and nextIndex==first+n and value==(if line==1 then 0 else 1);
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>The fixture separates the digits 0 and 1 with whitespace and an empty line. Each scan is
bounded by its own line, so neither intervening line should consume the next digit.</p>
</html>"));
  end checkLineScans;

  function checkTokenEnds "Check tokens at the inclusive byte limit"
    input Integer bytes[:];
    output Boolean ok;
  protected
    Integer nextIndex,first,n,value;
  algorithm
    (nextIndex,first,n):=T.scanIdentifier(bytes,1,2);
    assert(first==1 and n==2 and nextIndex==3,"Identifier crossed the boundary");
    (nextIndex,first,n):=T.scanString(bytes,4,5);
    assert(nextIndex==4 and n==0,"String found a closing quote outside the range");
    (nextIndex,value):=T.scanInteger(bytes,7,endIndex=7);
    assert(nextIndex==7 and value==0,"Sign consumed a digit outside the range");
    (nextIndex,value):=T.scanInteger(bytes,7,endIndex=8);
    ok:=nextIndex==9 and value==(-2);
    annotation(Documentation(info="<html>
<p>The range ends inside an identifier, a quoted string and a signed number in turn. A closing
quote or digit just beyond the limit must remain unavailable to the scanner.</p>
</html>"));
  end checkTokenEnds;

  function checkInteger "Compare an integer and the next byte position"
    input Integer bytes[:],startIndex;
    input Boolean unsigned;
    input Integer expectedNext,expectedValue;
    output Boolean ok;
  protected
    Integer nextIndex,value;
  algorithm
    (nextIndex,value):=T.scanInteger(bytes,startIndex,unsigned);
    ok:=nextIndex==expectedNext and value==expectedValue;
    annotation(Documentation(info="<html>
<p>Compare both the number and the position after a scan. For a rejected token the expected
number is zero and the expected position is the original start. Checking the number alone
would miss an unintended advance.</p>
</html>"));
  end checkInteger;

  function checkWords "Check identifier, quoted text and escape boundaries"
    input Integer bytes[:];
    output Boolean ok;
  protected
    Integer first,n,nextIndex;
  algorithm
    (nextIndex,first,n):=T.scanIdentifier(bytes);
    assert(first==3 and n==4 and nextIndex==7,"Incorrect identifier boundary");
    (nextIndex,first,n):=T.scanIdentifier(bytes,7);
    assert(nextIndex==7 and n==0,"A failed identifier consumed whitespace");
    (nextIndex,first,n):=T.scanString(bytes,7);
    assert(first==9 and n==5 and nextIndex==15,"Escaped quote or UTF-8 bytes changed");
    (nextIndex,first,n):=T.scanString(bytes,15);
    ok:=nextIndex==15 and n==0;
    annotation(Documentation(info="<html>
<p>The test combines leading whitespace, an identifier, a quoted value with an escape and
multibyte text, and an unterminated string. Positions and lengths count bytes, including the
bytes of the escape.</p>
</html>"));
  end checkWords;
  Integer nextIndex,number;
equation
  (nextIndex,number)=T.scanInteger({44,9,45,48,52,50,44},2,false);
initial algorithm
  assert(checkLines({65,66,10,10,67,68}),"Read past the final line");
  assert(checkLineScans({48,10,32,9,10,10,49}),"Lost the first or last digit");
  assert(checkTokenEnds({65,66,67,34,88,34,45,50,46}),"Decimal point after the integer boundary");
  assert(T.skipWhiteSpace({9,10,11,12,13,32})==7,"Whitespace at end of input");
  assert(checkWords({9,32,65,98,95,50,32,34,65,92,34,195,169,34,32,34,66}),"Unterminated string");
  assert(nextIndex==7 and number==(-42),"Signed integer and delimiter");
  assert(checkInteger({32,43,52},1,true,1,0),"Unsigned token with a sign");
  assert(checkInteger({32,49,46,48},1,false,1,0),"Integer prefix of a fraction");
  assert(checkInteger({49,69,45},1,false,1,0),"Integer prefix of an exponent");
  assert(checkInteger({49},2,false,2,0),"Read past end of input");
  assert(checkInteger(fill(48,99),1,true,100,0),"Last admissible token length");
  assert(checkInteger(fill(48,100),1,true,1,0),"Overlong token");
  assert(checkInteger(fill(57,30),1,true,1,0),"Overflowing integer");
  annotation(Documentation(info="<html>
<p>Scan fixed octet vectors using one-based inclusive ranges. The cases distinguish an empty
line from end of file and require a failed scan to leave the position unchanged. A sequence of
99 zero digits is admissible while 100 exceeds the token limit.</p>
</html>"));
end TextTests;
