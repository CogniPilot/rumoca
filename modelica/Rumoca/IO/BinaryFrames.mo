within Rumoca.IO;
encapsulated package BinaryFrames "MAT and zlib framing for Modelica and native binary transports"
  function wordByte "One little-endian octet of a nonnegative field"
    input Integer word;
    input Integer k;
    output Integer octet;
  protected
    Integer hi,place;
  algorithm
    place:=if k==1 then 1 elseif k==2 then 256 elseif k==3 then 65536 else 16777216;
    hi:=div(word,place);
    octet:=hi-256*div(hi,256);
  end wordByte;

  function level4Prefix "Little-endian full Real matrix"
    input Integer name[:];
    input Integer rows;
    input Integer columns;
    output Integer bytes[21+size(name,1)];
  algorithm
    bytes:=fill(0,21+size(name,1));
    for k in 1:4 loop
      bytes[4+k]:=wordByte(rows,k);
      bytes[8+k]:=wordByte(columns,k);
      bytes[16+k]:=wordByte(size(name,1)+1,k);
    end for;
    for k in 1:size(name,1) loop
      bytes[20+k]:=name[k];
    end for;
  end level4Prefix;

  function level5Prefix "miMATRIX flags, dimensions, padded name and real data tag"
    input Integer name[:];
    input Integer rows;
    input Integer columns;
    output Integer bytes[56+8*div(size(name,1)+7,8)];
  protected
    Integer n=8*div(size(name,1)+7,8);
    Integer count=8*rows*columns;
  algorithm
    bytes:=fill(0,56+8*div(size(name,1)+7,8));
    bytes[1]:=14;
    bytes[9]:=6;
    bytes[13]:=8;
    bytes[17]:=6;
    bytes[25]:=5;
    bytes[29]:=8;
    bytes[41]:=1;
    bytes[49+n]:=9;
    for k in 1:4 loop
      bytes[4+k]:=wordByte(48+n+count,k);
      bytes[32+k]:=wordByte(rows,k);
      bytes[36+k]:=wordByte(columns,k);
      bytes[44+k]:=wordByte(size(name,1),k);
      bytes[52+n+k]:=wordByte(count,k);
    end for;
    for k in 1:size(name,1) loop
      bytes[48+k]:=name[k];
    end for;
  end level5Prefix;

  function level5Header "MATLAB 5.0 descriptive text, version and byte order"
    output Integer bytes[128];
  protected
    constant Integer labelBytes[38]={
      77,65,84,76,65,66,32,53,46,48,32,77,65,84,45,102,105,108,101,44,
      32,67,114,101,97,116,101,100,32,98,121,32,82,117,109,111,99,97};
  algorithm
    bytes:=fill(0,128);
    for i in 1:38 loop
      bytes[i]:=labelBytes[i];
    end for;
    for i in 39:116 loop
      bytes[i]:=32;
    end for;
    bytes[126]:=1;
    bytes[127]:=73;
    bytes[128]:=77;
  end level5Header;

  function compressedTag "miCOMPRESSED payload length"
    input Integer length;
    output Integer bytes[8];
  algorithm
    bytes:=fill(0,8);
    bytes[1]:=15;
    for k in 1:4 loop
      bytes[4+k]:=wordByte(length,k);
    end for;
  end compressedTag;

  function zlibHeader "RFC 1950 header for a stored stream"
    output Integer bytes[2];
  algorithm
    bytes:={120,1};
  end zlibHeader;

  function storedBlock "RFC 1951 header for up to 65535 stored octets"
    input Integer n;
    input Boolean last;
    output Integer bytes[5];
  algorithm
    bytes:=fill(0,5);
    bytes[1]:=if last then 1 else 0;
    bytes[2]:=wordByte(n,1);
    bytes[3]:=wordByte(n,2);
    bytes[4]:=wordByte(65535-n,1);
    bytes[5]:=wordByte(65535-n,2);
  end storedBlock;

  function adler32 "Advance the RFC 1950 checksum over a buffer of octets"
    input Integer data[:];
    input Integer a0;
    input Integer b0;
    output Integer a;
    output Integer b;
  algorithm
    a:=a0;
    b:=b0;
    for k in 1:size(data,1) loop
      a:=a+data[k];
      a:=a-65521*div(a,65521);
      b:=b+a;
      b:=b-65521*div(b,65521);
    end for;
  end adler32;

  function checksum "RFC 1950 Adler-32 bytes in network order"
    input Integer a;
    input Integer b;
    output Integer bytes[4];
  algorithm
    bytes:=fill(0,4);
    bytes[1]:=wordByte(b,2);
    bytes[2]:=wordByte(b,1);
    bytes[3]:=wordByte(a,2);
    bytes[4]:=wordByte(a,1);
  end checksum;
end BinaryFrames;
