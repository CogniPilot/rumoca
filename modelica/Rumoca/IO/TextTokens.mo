within Rumoca.IO;
encapsulated package TextTokens "Decimal tokens in one-based octet ranges"
  constant Integer tokenLimit=100 "Exclusive length limit for MSL numeric tokens, including sign";

  function at "Return a sentinel after the last octet"
    input Integer bytes[:];
    input Integer i,endIndex;
    output Integer code;
  algorithm
    code:=if i>=1 and i<=endIndex and i<=size(bytes,1) then bytes[i] else -1;
  end at;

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
    output Integer pos;
  algorithm
    pos:=first;
    if first>=1 and first-1<=endIndex and endIndex<=size(bytes,1) then
      for i in first:endIndex loop
        if not isDigit(bytes[i]) then break; end if;
        pos:=i+1;
      end for;
    end if;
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
  end scanInteger;
end TextTokens;
