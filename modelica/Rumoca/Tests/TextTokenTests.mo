within Rumoca.Tests;
model TextTokenTests "Token limits, one-based positions and failure without consumption"
  import T=Rumoca.IO.TextTokens;
  Integer bytes[8]={32,9,45,52,50,44,53,46};
  Integer first=T.skipWhiteSpace(bytes,1,8);
  Integer next,number;
  Boolean overflow;
  Integer rejected,missing;
  Boolean rangeError;
  Integer words[10]={32,65,49,95,44,32,34,97,98,34};
  Integer endName,nameStart,nameLength,endString,textStart,textLength;
  Integer endReal;
  Real decimal;
  Boolean realOverflow;
equation
  (next,number,overflow)=T.scanInteger(bytes,1,false,8,42);
  (rejected,missing,rangeError)=T.scanInteger(bytes,1,false,8,41);
  (endName,nameStart,nameLength)=T.scanIdentifier(words,1,10);
  (endString,textStart,textLength)=T.scanString(words,endName+1,10);
  (endReal,decimal,realOverflow)=T.scanReal(bytes,7,false,8);
  assert(endName==5 and nameStart==2 and nameLength==3,"Identifier extent");
  assert(endString==11 and textStart==8 and textLength==2,"Quoted string extent");
  assert(endReal==9 and decimal==5 and not realOverflow,"Trailing decimal point");
  assert(first==3 and next==6 and number==(-42) and not overflow,"Signed integer at the limit");
  assert(rejected==1 and missing==0 and rangeError,"An overflowing token must not be consumed");
end TextTokenTests;
