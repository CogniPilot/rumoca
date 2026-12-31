within Rumoca.Tests;
model TextTokenTests "Token limits, one-based positions and failure without consumption"
  import T=Rumoca.IO.TextTokens;
  Integer bytes[8]={32,9,45,52,50,44,53,46};
  Integer first=T.skipWhiteSpace(bytes,1,8);
  Integer next,number;
  Boolean overflow;
  Integer rejected,missing;
  Boolean rangeError;
equation
  (next,number,overflow)=T.scanInteger(bytes,1,false,8,42);
  (rejected,missing,rangeError)=T.scanInteger(bytes,1,false,8,41);
  assert(first==3 and next==6 and number==(-42) and not overflow,"Signed integer at the limit");
  assert(rejected==1 and missing==0 and rangeError,"An overflowing token must not be consumed");
end TextTokenTests;
