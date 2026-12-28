within Rumoca.IO;
package Bytes "Binary file I/O and one-based byte-buffer operations"
  constant String printable=" !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~";

  impure function fileSize = FileIO.fileSize "Length of a binary file in octets";
  impure function readRange = FileIO.readRange "Read octets starting at a zero-based offset";
  impure function writeFile = FileIO.writeFile "Replace a file with a byte buffer";
  impure function readFile "Read a binary file into octets represented by Integers from 0 through 255"
    input String path;
    output Integer bytes[:];
  algorithm
    bytes:=readRange(path,0,fileSize(path));
  end readFile;
  function unsignedValue "Read at most four octets into an exactly representable Real"
    input Integer bytes[:],first,width;
    input Boolean littleEndian=true;
    output Real value=0;
  protected
    Integer b;
  algorithm
    assert(width>=1 and width<=4 and first>=1 and first-1<=size(bytes,1)-width,"Invalid byte range");
    for i in 1:width loop
      b:=bytes[if littleEndian then first+width-i else first+i-1];
      assert(b>=0 and b<=255,"Invalid octet");
      value:=256*value+b;
    end for;
  end unsignedValue;
  function number "Read an unsigned length or offset within Modelica's Integer range"
    input Integer bytes[:],first,width;
    input Boolean littleEndian=true;
    output Integer value;
  protected
    Real n=unsignedValue(bytes,first,width,littleEndian);
  algorithm
    assert(n<=Modelica.Constants.Integer_inf,"Length exceeds Modelica Integer range");
    value:=integer(n);
  end number;
  function ascii "Convert printable ASCII and whitespace in a byte range to a string"
    input Integer bytes[:],first,length;
    output String text="";
  protected
    Integer c;
  algorithm
    assert(first>=1 and length>=0 and first-1<=size(bytes,1)-length,"Invalid text range");
    for i in first:first+length-1 loop
      c:=bytes[i];
      if c==10 or c==13 or c==9 then
        text:=text+" ";
      else
        assert(c>=32 and c<=126,"Expected printable ASCII");
        text:=text+Modelica.Utilities.Strings.substring(printable,c-31,c-31);
      end if;
    end for;
  end ascii;
  function asciiOctets "Encode printable ASCII in an octet buffer"
    import S=Modelica.Utilities.Strings;
    input String text;
    output Integer bytes[S.length(text)];
  protected
    Integer code;
  algorithm
    for i in 1:size(bytes,1) loop
      code:=S.find(printable,S.substring(text,i,i));
      assert(code>0,"Expected printable ASCII");
      bytes[i]:=code+31;
    end for;
  end asciiOctets;

  function float32 "Decode a finite IEEE 754 binary32 bit pattern"
    input Real bits;
    output Real value;
  protected
    Integer exponent=integer(mod(floor(bits/8388608.0),256.0));
    Real fraction=mod(bits,8388608.0)/8388608.0;
  algorithm
    assert(exponent<>255,"Non-finite binary32 value");
    value:=(if bits>=2147483648.0 then -1 else 1)*(if exponent==0 then fraction*2.0^(-126) else (1+fraction)*2.0^(exponent-127));
  end float32;
  function float64 "Decode finite IEEE 754 binary64 from two unsigned 32-bit words"
    input Real high,low;
    output Real value;
  protected
    Integer exponent=integer(mod(floor(high/1048576.0),2048.0));
    Real fraction=(mod(high,1048576.0)*4294967296.0+low)/4503599627370496.0;
  algorithm
    assert(exponent<>2047,"Non-finite binary64 value");
    value:=(if high>=2147483648.0 then -1 else 1)*
      (if exponent==0 then fraction*2.0^(-1022) else (1+fraction)*2.0^(exponent-1023));
  end float64;

  function real64 "Read one finite binary64 value from a byte buffer"
    input Integer bytes[:],first;
    input Boolean littleEndian=true;
    output Real value;
  algorithm
    value:=float64(unsignedValue(bytes,first+(if littleEndian then 4 else 0),4,littleEndian),
      unsignedValue(bytes,first+(if littleEndian then 0 else 4),4,littleEndian));
  end real64;
end Bytes;
