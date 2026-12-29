within Rumoca.Tests;
model TextTests "One-based line and token boundaries, including failed scans"
  import T=Rumoca.IO.Text;

  function checkLines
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
  end checkLines;

  function checkInteger
    input Integer bytes[:],startIndex;
    input Boolean unsigned;
    input Integer expectedNext,expectedValue;
    output Boolean ok;
  protected
    Integer nextIndex,value;
  algorithm
    (nextIndex,value):=T.scanInteger(bytes,startIndex,unsigned);
    ok:=nextIndex==expectedNext and value==expectedValue;
  end checkInteger;

  function checkWords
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
  end checkWords;
  Integer nextIndex,number;
equation
  (nextIndex,number)=T.scanInteger({44,9,45,48,52,50,44},2,false);
initial algorithm
  assert(checkLines({65,66,10,10,67,68}),"Read past the final line");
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
end TextTests;
