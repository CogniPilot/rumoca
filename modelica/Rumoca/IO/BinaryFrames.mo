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
    annotation(Documentation(info="<html>
<p>Use k from 1 through 4 to select an octet of a nonnegative word, least significant first.
For 513 the first two octets are 1 and 2.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply printable name octets without a terminator. The prefix includes the terminating zero
and takes 21 bytes plus the name length. Append binary64 values in column order.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>The prefix stores matrix metadata and pads the name to a multiple of eight bytes. Supply
the unpadded name and the two matrix extents. The returned prefix ends before the real
data.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Start a v6 or v7 MAT buffer with this 128-byte header. A Level 5 matrix element or its
compressed wrapper follows the byte-order marker.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Pass the length of the wrapped zlib stream in octets. The result is the eight-byte MAT
element tag. Its length field excludes those eight bytes.</p>
</html>"));
  end compressedTag;

  function zlibHeader "RFC 1950 header for a stored stream"
    output Integer bytes[2];
  algorithm
    bytes:={120,1};
    annotation(Documentation(info="<html>
<p>These two bytes precede the stored DEFLATE blocks. Complete the stream with
<a href=\"modelica://Rumoca.IO.BinaryFrames.checksum\">checksum</a> or use
<a href=\"modelica://Rumoca.IO.Deflate.zlibStored\">zlibStored</a> to assemble all three
parts.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply a payload length from 0 through 65535 and set last only for the final block. The
five-byte header includes the length and its complement. Append the payload separately.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>For the first chunk use accumulators 1 and 0. Feed the two returned accumulators into the
next chunk in order. An empty chunk leaves both values unchanged.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Serialize the two final accumulators as four bytes in network order. For an empty input the
initial pair {1,0} gives the trailer {0,0,0,1}.</p>
</html>"));
  end checksum;
  annotation(Documentation(info="<html>
<p>These helpers construct byte sequences for MAT matrix records and zlib streams. To encode
an entire matrix from its name and values, start with
<a href=\"modelica://Rumoca.IO.MAT.encodeRealMatrix\">encodeRealMatrix</a>.</p>
</html>"));
end BinaryFrames;
