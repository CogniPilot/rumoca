within Rumoca.Tests;
model MATEncodingTests "Dense MAT v4, v6 and v7 bytes at the normal and subnormal boundary"
  import MAT=Rumoca.IO.MAT;
  constant Integer expected[72]={
    0,0,0,0, 2,0,0,0, 3,0,0,0, 0,0,0,0, 4,0,0,0, 70,70,84,0,
    0,0,0,0,0,0,248,63, 0,0,0,0,0,0,240,191,
    0,0,0,0,0,0,16,0, 0,0,0,0,0,0,8,0,
    0,0,0,0,0,0,224,127, 0,0,0,0,0,0,0,0};
  constant Integer name[3]={70,70,84};
  constant Integer other[30]={0,0,0,0,1,0,0,0,1,0,0,0,0,0,0,0,2,0,0,0,66,0,0,0,0,0,0,0,240,63};
  Real matrix[2,3]=[1.5+time,2.0^(-1022),2.0^1023;-1,2.0^(-1023),0];
  Integer bytes[72],v6[240],v7[259],update[72],first,last;
algorithm
  when initial() then
    bytes:=MAT.encodeLevel4(name,matrix);
    v6:=MAT.encodeLevel5(name,matrix,false);
    v7:=MAT.encodeLevel5(name,matrix,true);
    (update,first,last):=MAT.planLevel4Update(cat(1,other,expected),name,matrix);
    assert(first==30 and last==102 and max(abs(update-expected))==0,"Incorrect replacement range or data");
    assert(max(abs(bytes-expected))==0,"Incorrect MAT header, column order or double encoding");
    assert(v6[129]==14 and v6[133]==104 and max(abs(v6[177:179]-name))==0 and
      max(abs(v6[193:240]-expected[25:72]))==0,"Incorrect level 5 matrix data");
    assert(max(abs(v7[1:128]-v6[1:128]))==0 and v7[129]==15 and v7[133]==123 and
      max(abs(v7[137:143]-{120,1,1,112,0,143,255}))==0 and
      max(abs(v7[144:255]-v6[129:240]))==0 and
      max(abs(v7[256:259]-{254,167,6,23}))==0,"Incorrect compressed element or Adler-32 checksum");
  end when;
end MATEncodingTests;
