within Rumoca.Tests;
model MATEncodingTests "Dense MAT v4 bytes at the normal and subnormal boundary"
  import MAT=Rumoca.IO.MAT;
  constant Integer expected[72]={
    0,0,0,0, 2,0,0,0, 3,0,0,0, 0,0,0,0, 4,0,0,0, 70,70,84,0,
    0,0,0,0,0,0,248,63, 0,0,0,0,0,0,240,191,
    0,0,0,0,0,0,16,0, 0,0,0,0,0,0,8,0,
    0,0,0,0,0,0,224,127, 0,0,0,0,0,0,0,0};
  Real x=1.5+time;
  Integer bytes[72];
algorithm
  when initial() then
    bytes:=MAT.encodeLevel4({70,70,84},[x,2.0^(-1022),2.0^1023;-1,2.0^(-1023),0]);
    assert(max(abs(bytes-expected))==0,"Incorrect MAT header, column order or double encoding");
  end when;
end MATEncodingTests;
