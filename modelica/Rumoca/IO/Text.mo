within Rumoca.IO;
package Text "Read lines and tokens at one-based positions in an octet buffer"
  function lineRange "Locate a numbered line, excluding its line feed"
    input Integer bytes[:];
    input Integer lineNumber(min=1);
    output Integer first=1;
    output Integer length=0;
    output Boolean endOfFile=true;
  protected
    Integer line=1;
  algorithm
    assert(lineNumber>=1,"Line numbers start at one");
    for i in 1:size(bytes,1) loop
      if bytes[i]==10 then
        if line==lineNumber then
          length:=i-first;
          endOfFile:=false;
          return;
        end if;
        line:=line+1;
        first:=i+1;
      end if;
    end for;
    if line==lineNumber and first<=size(bytes,1) then
      length:=size(bytes,1)-first+1;
      endOfFile:=false;
    end if;
  end lineRange;

  function skipWhiteSpace "Skip ASCII space and the five whitespace control characters"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Integer endIndex(min=0)=size(bytes,1) "Last octet in the scan";
    output Integer nextIndex=startIndex;
  algorithm
    assert(startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1),"Invalid text position");
    for i in startIndex:endIndex loop
      if bytes[i]<>32 and (bytes[i]<9 or bytes[i]>13) then
        break;
      end if;
      nextIndex:=i+1;
    end for;
  end skipWhiteSpace;

  function scanIdentifier "Locate a simple identifier starting with an ASCII letter"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Integer first=startIndex;
    output Integer length=0;
  protected
    Integer pos=skipWhiteSpace(bytes,startIndex,endIndex);
  algorithm
    if not isLetter(at(bytes,pos,endIndex)) then return; end if;
    assert(pos>=1 and pos<=endIndex and endIndex<=size(bytes,1),"Invalid identifier position");
    first:=pos;
    nextIndex:=pos+1;
    for i in pos+1:endIndex loop
      if not (isLetter(bytes[i]) or isDigit(bytes[i]) or bytes[i]==95) then
        break;
      end if;
      nextIndex:=i+1;
    end for;
    length:=nextIndex-first;
  end scanIdentifier;

  function scanString "Locate the contents of a nonempty quoted string, preserving escapes"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Integer first=startIndex;
    output Integer length=0;
  protected
    Integer pos=skipWhiteSpace(bytes,startIndex,endIndex);
  algorithm
    if at(bytes,pos,endIndex)<>34 then return; end if;
    assert(pos>=1 and pos<=endIndex and endIndex<=size(bytes,1),"Invalid string position");
    for i in pos+1:endIndex loop
      if bytes[i]==0 then return; end if;
      if bytes[i]==34 and bytes[i-1]<>92 then
        if i>pos+1 then
          first:=pos+1;
          length:=i-first;
          nextIndex:=i+1;
        end if;
        return;
      end if;
    end for;
  end scanString;

  function natural "Decode a nonempty range of decimal digits within the Integer range"
    input Integer bytes[:];
    input Integer first,last;
    output Integer value=0;
    output Boolean valid=false;
  protected
    Integer magnitude=0,digit;
  algorithm
    if first<1 or last>size(bytes,1) or first>last then return; end if;
    for i in first:last loop
      if not isDigit(bytes[i]) then return; end if;
      digit:=bytes[i]-48;
      if magnitude>div(Modelica.Constants.Integer_inf-digit,10) then return; end if;
      magnitude:=10*magnitude+digit;
    end for;
    value:=magnitude;
    valid:=true;
  end natural;

  function scanInteger "Read a signed decimal integer unless it begins a real token"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Boolean unsigned=false;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Integer number=0;
  protected
    Integer token=skipWhiteSpace(bytes,startIndex,endIndex);
    Integer sign=at(bytes,token,endIndex);
    Integer first=token;
    Integer finish,suffix,magnitude;
    Boolean valid;
  algorithm
    if isSign(sign) then
      if unsigned then return; end if;
      first:=token+1;
    end if;
    finish:=pastDigits(bytes,first,endIndex);
    suffix:=at(bytes,finish,endIndex);
    if finish-token>=tokenLimit or suffix==46 or isExponent(suffix) then return; end if;
    (magnitude,valid):=natural(bytes,first,finish-1);
    if valid then
      number:=if sign==45 then -magnitude else magnitude;
      nextIndex:=finish;
    end if;
  end scanInteger;

  function scanReal "Read a finite decimal Real with an optional point and exponent"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Boolean unsigned=false;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Real number=0.0;
  protected
    Integer token=skipWhiteSpace(bytes,startIndex,endIndex);
    Integer sign=at(bytes,token,endIndex);
    Integer first=token+(if isSign(sign) then 1 else 0);
    Integer point,finish,pos,exponent=0;
    Boolean valid;
    Real magnitude;
  algorithm
    if unsigned and isSign(sign) then return; end if;
    point:=pastDigits(bytes,first,endIndex);
    finish:=if at(bytes,point,endIndex)==46 then pastDigits(bytes,point+1,endIndex) else point;
    if point==first and finish<=point+1 then return; end if;
    pos:=finish;
    if isExponent(at(bytes,pos,endIndex)) then
      (pos,exponent):=scanExponent(bytes,pos+1,endIndex);
      if pos==0 then return; end if;
    end if;
    if pos-token>=tokenLimit then return; end if;
    (magnitude,valid):=decimalValue(bytes,first,finish,exponent-max(0,finish-point-1));
    if valid then
      nextIndex:=pos;
      number:=if sign==45 then -magnitude else magnitude;
    end if;
  end scanReal;

protected
  constant Integer tokenLimit=100 "Exclusive length limit for MSL numeric tokens, including sign";

  function at "Return a sentinel after the last octet"
    input Integer bytes[:];
    input Integer i,endIndex;
    output Integer code;
  algorithm
    code:=if i>=1 and i<=endIndex and i<=size(bytes,1) then bytes[i] else -1;
  end at;

  function isLetter
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=(c>=65 and c<=90) or (c>=97 and c<=122);
  end isLetter;

  function isDigit
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=c>=48 and c<=57;
  end isDigit;

  function isSign
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=c==43 or c==45;
  end isSign;

  function isExponent
    input Integer c;
    output Boolean yes;
  algorithm
    yes:=c==69 or c==101;
  end isExponent;

  function pastDigits
    input Integer bytes[:];
    input Integer first,endIndex;
    output Integer pos=first;
  algorithm
    assert(first>=1 and first-1<=endIndex and endIndex<=size(bytes,1),"Invalid digit position");
    for i in first:endIndex loop
      if not isDigit(bytes[i]) then break; end if;
      pos:=i+1;
    end for;
  end pastDigits;

  function scanExponent "Return position zero if the exponent has no digits"
    input Integer bytes[:],startIndex,endIndex;
    output Integer pos;
    output Integer exponent=0;
  protected
    Integer sign=at(bytes,startIndex,endIndex);
    Integer first=startIndex+(if isSign(sign) then 1 else 0);
  algorithm
    assert(first>=1 and first-1<=endIndex and endIndex<=size(bytes,1),"Invalid exponent position");
    pos:=0;
    for i in first:endIndex loop
      if not isDigit(bytes[i]) then break; end if;
      // With fewer than 100 digits, larger powers have the same range outcome.
      exponent:=min(1000,10*exponent+bytes[i]-48);
      pos:=i+1;
    end for;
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
    assert(first>=1 and first<finish and finish<=size(bytes,1)+1,"Invalid decimal range");
    for i in first:finish-1 loop
      if bytes[i]<>46 and (digits>0 or bytes[i]<>48) then
        digits:=digits+1;
        if digits<=15 then significand:=10.0*significand+(bytes[i]-48); end if;
      end if;
    end for;
    if digits==0 or digits-1+power< -324 then
      value:=0.0;
    elseif digits-1+power>308 then
      valid:=false;
    elseif digits<=15 and places<=22 then
      // Both operands are exact in binary64. Only the final operation rounds.
      for i in 1:places loop scale:=scale*10.0; end for;
      value:=if power<0 then significand/scale else significand*scale;
    else
      (value,valid):=roundedRatio(bytes,first,finish,power);
    end if;
  end decimalValue;

  // At most 99 digits and decimal order >= -324 require at most 10^422
  // in the denominator. A doubled remainder still fits in 54 limbs.
  constant Integer limbs=54;
  constant Integer radix=100000000;
  constant Integer tens[8]={1,10,100,1000,10000,100000,1000000,10000000};

  function roundedRatio "Round an exact decimal fraction to the nearest binary64, ties to even"
    input Integer bytes[:],first,finish,power;
    output Real value=0.0;
    output Boolean valid=false;
  protected
    Integer num[limbs]=fill(0,limbs),den[limbs]=fill(0,limbs),next[limbs];
    Integer place=max(0,power),index,e=0,comparison;
    Boolean bit=false;
    Real significand=0.0;
  algorithm
    assert(first>=1 and first<finish and finish<=size(bytes,1)+1,"Invalid decimal range");
    for i in finish-1:-1:first loop
      if bytes[i]<>46 then
        index:=1+div(place,8);
        num[index]:=num[index]+(bytes[i]-48)*tens[1+mod(place,8)];
        place:=place+1;
      end if;
    end for;
    place:=max(0,-power);
    den[1+div(place,8)]:=tens[1+mod(place,8)];

    // Normalize into [1,2), keeping the minimum normal exponent for subnormals.
    if compare(num,den)<0 then
      for i in 1:1022 loop
        num:=twice(num);
        e:=e-1;
        if compare(num,den)>=0 then break; end if;
      end for;
    else
      for i in 1:1024 loop
        next:=twice(den);
        if compare(num,next)<0 then break; end if;
        den:=next;
        e:=e+1;
      end for;
    end if;
    if e>1023 then return; end if;

    // Long division leaves twice the final remainder for the rounding test.
    for i in 1:53 loop
      bit:=compare(num,den)>=0;
      if bit then num:=difference(num,den); end if;
      significand:=2.0*significand+(if bit then 1.0 else 0.0);
      num:=twice(num);
    end for;
    comparison:=compare(num,den);
    if comparison>0 or (comparison==0 and bit) then significand:=significand+1.0; end if;
    if e==1023 and significand==9007199254740992.0 then return; end if;
    value:=(significand/4503599627370496.0)*2.0^e;
    valid:=true;
  end roundedRatio;

  function compare
    input Integer a[limbs],b[limbs];
    output Integer order=0;
  algorithm
    for i in limbs:-1:1 loop
      if a[i]<>b[i] then
        order:=if a[i]>b[i] then 1 else -1;
        return;
      end if;
    end for;
  end compare;

  function twice
    input Integer a[limbs];
    output Integer result[limbs];
  protected
    Integer carry=0,v;
  algorithm
    for i in 1:limbs loop
      v:=2*a[i]+carry;
      carry:=if v>=radix then 1 else 0;
      result[i]:=v-carry*radix;
    end for;
    assert(carry==0,"Decimal limb overflow");
  end twice;

  function difference "Exact subtraction for a >= b"
    input Integer a[limbs],b[limbs];
    output Integer result[limbs];
  protected
    Integer borrow=0,v;
  algorithm
    for i in 1:limbs loop
      v:=a[i]-b[i]-borrow;
      borrow:=if v<0 then 1 else 0;
      result[i]:=v+borrow*radix;
    end for;
    assert(borrow==0,"Negative decimal remainder");
  end difference;
  annotation(Documentation(info="<html><p>The scanners leave <code>nextIndex</code> at <code>startIndex</code> on failure, even after leading whitespace. A successful scan advances to the first byte past the token. All indices and lengths count octets, starting at one for the first byte. The string and identifier results refer to slices of the original buffer, including both bytes of an escaped quote.</p>
  <p><code>scanReal</code> rounds finite decimal input to the nearest binary64 value with ties to even. Overflow fails the scan. Very small magnitudes may round to zero.</p></html>"));
end Text;
