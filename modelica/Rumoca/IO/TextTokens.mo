within Rumoca.IO;
encapsulated package TextTokens "Text and numeric tokens in one-based octet ranges"
  constant Integer tokenLimit=100 "Exclusive length limit for MSL numeric tokens, including sign";

  function at "Return a sentinel after the last octet"
    input Integer bytes[:];
    input Integer i,endIndex;
    output Integer code;
  algorithm
    code:=if i>=1 and i<=endIndex and i<=size(bytes,1) then bytes[i] else -1;
    annotation(Documentation(info="<html>
<p>Supply an inclusive upper bound. A position before 1, after that bound or past the vector
returns −1, distinct from every valid octet including zero.</p>
</html>"));
  end at;

  function isDigit "Recognize an ASCII decimal digit"
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=c>=48 and c<=57;
    annotation(Documentation(info="<html>
<p>The ASCII range 48 through 57 denotes a decimal digit. Pass the byte code, so 53 represents
the digit 5. The numeric value 5 itself is a control code.</p>
</html>"));
  end isDigit;

  function isSign "Recognize an ASCII plus or minus sign"
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=c==43 or c==45;
    annotation(Documentation(info="<html>
<p>Only ASCII plus and minus, codes 43 and 45, count as signs. A negative sentinel from
<a href=\"modelica://Rumoca.IO.TextTokens.at\">at</a> cannot start a signed token.</p>
</html>"));
  end isSign;

  function isExponent "Recognize a decimal exponent marker"
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=c==69 or c==101;
    annotation(Documentation(info="<html>
<p>The scanner recognizes ASCII E and e as exponent markers. This test classifies a single
byte. A complete exponent still needs decimal digits.</p>
</html>"));
  end isExponent;

  function pastDigits "Locate the first byte after a run of digits"
    input Integer bytes[:];
    input Integer first,endIndex;
    output Integer pos;
  algorithm
    pos:=first;
    if first>=1 and first-1<=endIndex and endIndex<=size(bytes,1) then
      for i in first:endIndex loop
        if not isDigit(bytes[i]) then break; end if;
        pos:=i+1;
      end for;
    end if;
    annotation(Documentation(info="<html>
<p>Start at the first candidate digit. The returned position is just after the last
consecutive digit, or first when no digit is present. Subtract first to obtain the digit
count.</p>
</html>"));
  end pastDigits;

  function skipWhiteSpace "Skip ASCII space and the five whitespace control characters"
    input Integer bytes[:];
    input Integer startIndex;
    input Integer endIndex;
    output Integer nextIndex;
  algorithm
    nextIndex:=startIndex;
    if startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1) then
      for i in startIndex:endIndex loop
        if bytes[i]<>32 and (bytes[i]<9 or bytes[i]>13) then
          break;
        end if;
        nextIndex:=i+1;
      end for;
    end if;
    annotation(Documentation(info="<html>
<p>Scan bytes 9 through 13 and 32 up to the inclusive bound. An invalid range leaves the
starting position unchanged. The wrapper
<a href=\"modelica://Rumoca.IO.Text.skipWhiteSpace\">skipWhiteSpace</a> checks bounds before
scanning.</p>
</html>"));
  end skipWhiteSpace;

  function natural "Read an exact range of digits up to the specified magnitude"
    input Integer bytes[:],first,last,limit;
    output Integer value;
    output Boolean valid;
  protected
    Integer digit;
  algorithm
    value:=0;
    valid:=false;
    if first>=1 and first<=last and last<=size(bytes,1) then
      valid:=true;
      for i in first:last loop
        digit:=bytes[i]-48;
        if not isDigit(bytes[i]) or digit>limit or value>div(limit-digit,10) then
          valid:=false;
          value:=0;
          break;
        end if;
        value:=10*value+digit;
      end for;
    end if;
    annotation(Documentation(info="<html>
<p>Supply a magnitude limit and exact inclusive digit range. The function checks the bound
before accumulating another digit. Invalid input returns zero with a false validity flag.</p>
</html>"));
  end natural;

  function scanInteger "Keep the original index for a missing token and distinguish overflow"
    input Integer bytes[:],startIndex;
    input Boolean unsigned;
    input Integer endIndex,limit;
    output Integer nextIndex;
    output Integer number;
    output Boolean overflow;
  protected
    Integer token,sign,first,finish,suffix,magnitude;
    Boolean valid;
  algorithm
    nextIndex:=startIndex;
    number:=0;
    overflow:=false;
    token:=skipWhiteSpace(bytes,startIndex,endIndex);
    sign:=at(bytes,token,endIndex);
    first:=token+(if isSign(sign) then 1 else 0);
    finish:=pastDigits(bytes,first,endIndex);
    suffix:=at(bytes,finish,endIndex);
    if not (unsigned and isSign(sign)) and first<finish and
        finish-token<tokenLimit and suffix<>46 and not isExponent(suffix) then
      (magnitude,valid):=natural(bytes,first,finish-1,limit);
      overflow:=not valid;
      if valid then
        number:=if sign==45 then -magnitude else magnitude;
        nextIndex:=finish;
      end if;
    end if;
    annotation(Documentation(info="<html>
<p>The third result distinguishes a magnitude beyond the supplied limit from a missing
integer. Either failure restores the initial index. Use the original byte range when retrying
as a Real.</p>
</html>"));
  end scanInteger;

  function scanIdentifier "Locate a simple identifier starting with an ASCII letter"
    input Integer bytes[:];
    input Integer startIndex;
    input Integer endIndex;
    output Integer nextIndex=startIndex;
    output Integer first=startIndex;
    output Integer length=0;
  protected
    Integer pos=skipWhiteSpace(bytes,startIndex,endIndex);
  algorithm
    if pos>=1 and pos<=endIndex and endIndex<=size(bytes,1) and isLetter(at(bytes,pos,endIndex)) then
      first:=pos;
      nextIndex:=pos+1;
      for i in pos+1:endIndex loop
        if not (isLetter(bytes[i]) or isDigit(bytes[i]) or bytes[i]==95) then
          break;
        end if;
        nextIndex:=i+1;
      end for;
      length:=nextIndex-first;
    end if;
    annotation(Documentation(info="<html>
<p>The first and length results identify a contiguous slice after any leading whitespace.
Delimiters remain available at the returned next index. The scan cannot extend beyond the
inclusive bound.</p>
</html>"));
  end scanIdentifier;

  function scanString "Locate the contents of a nonempty quoted string, preserving escapes"
    input Integer bytes[:];
    input Integer startIndex;
    input Integer endIndex;
    output Integer nextIndex=startIndex;
    output Integer first=startIndex;
    output Integer length=0;
  protected
    Integer pos=skipWhiteSpace(bytes,startIndex,endIndex);
  algorithm
    if pos>=1 and pos<=endIndex and endIndex<=size(bytes,1) and at(bytes,pos,endIndex)==34 then
      for i in pos+1:endIndex loop
        if bytes[i]==0 or (i==pos+1 and bytes[i]==34) then break; end if;
        if bytes[i]==34 and bytes[i-1]<>92 then
          first:=pos+1;
          length:=i-first;
          nextIndex:=i+1;
          break;
        end if;
      end for;
    end if;
    annotation(Documentation(info="<html>
<p>The opening and closing quotes must fit inside the supplied range. Escapes occupy their
original bytes. Use the returned slice before converting to text so byte positions remain
meaningful.</p>
</html>"));
  end scanString;

  function scanReal "Read a finite decimal Real with an optional point and exponent"
    input Integer bytes[:];
    input Integer startIndex;
    input Boolean unsigned;
    input Integer endIndex;
    output Integer nextIndex=startIndex;
    output Real number=0.0;
    output Boolean overflow=false;
  protected
    Integer token=skipWhiteSpace(bytes,startIndex,endIndex);
    Integer sign=at(bytes,token,endIndex);
    Integer first=token+(if isSign(sign) then 1 else 0);
    Integer point,finish,pos=0,exponent=0;
    Boolean valid;
    Real magnitude;
  algorithm
    point:=pastDigits(bytes,first,endIndex);
    finish:=if at(bytes,point,endIndex)==46 then pastDigits(bytes,point+1,endIndex) else point;
    if not (unsigned and isSign(sign)) and (point>first or finish>point+1) then
      pos:=finish;
      if isExponent(at(bytes,pos,endIndex)) then
        (pos,exponent):=scanExponent(bytes,pos+1,endIndex);
      end if;
    end if;
    if pos>0 and pos-token<tokenLimit then
      (magnitude,valid):=decimalValue(bytes,first,finish,exponent-max(0,finish-point-1));
      overflow:=not valid;
      if valid then
        nextIndex:=pos;
        number:=if sign==45 then -magnitude else magnitude;
      end if;
    end if;
    annotation(Documentation(info="<html>
<p>The decimal scanner operates on bytes without first converting a whole file to a string.
Use unsigned to disallow signed input. A successful scan advances past the token even when the
rounded value is zero.</p>
</html>"));
  end scanReal;

protected
  function isLetter
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=(c>=65 and c<=90) or (c>=97 and c<=122);
  end isLetter;

  function scanExponent "Return position zero if the exponent has no digits"
    input Integer bytes[:],startIndex,endIndex;
    output Integer pos;
    output Integer exponent=0;
  protected
    Integer sign=at(bytes,startIndex,endIndex);
    Integer first=startIndex+(if isSign(sign) then 1 else 0);
  algorithm
    pos:=0;
    if first>=1 and first-1<=endIndex and endIndex<=size(bytes,1) then
      for i in first:endIndex loop
        if not isDigit(bytes[i]) then break; end if;
        // With fewer than 100 digits, larger powers have the same range outcome.
        exponent:=min(1000,10*exponent+bytes[i]-48);
        pos:=i+1;
      end for;
    end if;
    if sign==45 then exponent:=-exponent; end if;
  end scanExponent;

  function decimalValue "Convert the magnitude of an already checked decimal token"
    input Integer bytes[:],first,finish,power;
    output Real value=0.0;
    output Boolean valid=true;
  protected
    Integer digits=0,places=abs(power);
    Real significand=0.0,scale=1.0;
  algorithm
    if first>=1 and first<finish and finish<=size(bytes,1)+1 then
      for i in first:finish-1 loop
        if bytes[i]<>46 and digits<15 then
          significand:=10.0*significand+(bytes[i]-48);
        end if;
        if bytes[i]<>46 and (digits>0 or bytes[i]<>48) then
          digits:=digits+1;
        end if;
      end for;
    end if;
    if digits==0 or digits-1+power< -324 then
      value:=0.0;
    elseif digits-1+power>308 then
      valid:=false;
    elseif digits<=15 and places<=22 then
      // Both operands are exact in binary64. Only the final operation rounds.
      for i in 1:places loop scale:=10.0*scale; end for;
      value:=if power<0 then significand/scale else significand*scale;
    else
      (value,valid):=roundedRatio(bytes,first,finish,power);
    end if;
  end decimalValue;

  // At most 99 digits and decimal order >= -324 require at most 10^422
  // in the denominator. A doubled remainder still fits in 54 limbs.
  constant Integer limbs=54;
  constant Integer radix=100000000;

  function roundedRatio "Round an exact decimal fraction to the nearest binary64, ties to even"
    input Integer bytes[:],first,finish,power;
    output Real value=0.0;
    output Boolean valid=false;
  protected
    Integer tens[8]={1,10,100,1000,10000,100000,1000000,10000000};
    Integer num[limbs]=fill(0,limbs),den[limbs]=fill(0,limbs),next[limbs];
    Integer place=max(0,power),index,e=0,comparison;
    Boolean bit=false,ok=true;
    Real significand=0.0;
  algorithm
    if first>=1 and first<finish and finish<=size(bytes,1)+1 then
      for i in finish-1:-1:first loop
        if bytes[i]<>46 then
          index:=1+div(place,8);
          num[index]:=num[index]+(bytes[i]-48)*tens[1+place-8*div(place,8)];
          place:=place+1;
        end if;
      end for;
    end if;
    place:=max(0,-power);
    den[1+div(place,8)]:=tens[1+place-8*div(place,8)];

    // Normalize into [1,2), keeping the minimum normal exponent for subnormals.
    if compare(num,den)<0 then
      for i in 1:1022 loop
        (num,ok):=twice(num);
        if not ok then break; end if;
        e:=e-1;
        if compare(num,den)>=0 then break; end if;
      end for;
    else
      for i in 1:1024 loop
        (next,ok):=twice(den);
        if not ok then break; end if;
        if compare(num,next)<0 then break; end if;
        den:=next;
        e:=e+1;
      end for;
    end if;
    if ok and e<=1023 then
      // Long division leaves twice the final remainder for the rounding test.
      for i in 1:53 loop
        bit:=compare(num,den)>=0;
        if bit then
          (num,ok):=difference(num,den);
        end if;
        if not ok then break; end if;
        significand:=2.0*significand+(if bit then 1.0 else 0.0);
        (num,ok):=twice(num);
        if not ok then break; end if;
      end for;
      comparison:=compare(num,den);
      if comparison>0 or (comparison==0 and bit) then significand:=1.0+significand; end if;
      if ok and not (e==1023 and significand==9007199254740992.0) then
        value:=(significand/4503599627370496.0)*2.0^e;
        valid:=true;
      end if;
    end if;
  end roundedRatio;

  function compare
    input Integer a[limbs],b[limbs];
    output Integer order=0;
  algorithm
    for i in limbs:-1:1 loop
      if a[i]<>b[i] then
        order:=if a[i]>b[i] then 1 else -1;
        break;
      end if;
    end for;
  end compare;

  function twice
    input Integer a[limbs];
    output Integer result[limbs]=fill(0,limbs);
    output Boolean ok;
  protected
    Integer carry=0,v;
  algorithm
    for i in 1:limbs loop
      v:=2*a[i]+carry;
      carry:=if v>=radix then 1 else 0;
      result[i]:=v-carry*radix;
    end for;
    ok:=carry==0;
  end twice;

  function difference "Exact subtraction for a >= b"
    input Integer a[limbs],b[limbs];
    output Integer result[limbs]=fill(0,limbs);
    output Boolean ok;
  protected
    Integer borrow=0,v;
  algorithm
    for i in 1:limbs loop
      v:=a[i]-b[i]-borrow;
      borrow:=if v<0 then 1 else 0;
      result[i]:=v+borrow*radix;
    end for;
    ok:=borrow==0;
  end difference;
  annotation(Documentation(info="<html>
<p>These scanners work on inclusive, one-based byte ranges. Use
<a href=\"modelica://Rumoca.IO.Text\">Text</a> for the public scanning functions with default
bounds. The numeric token length limit of 100 is exclusive and includes any sign.</p>
</html>"));
end TextTokens;
