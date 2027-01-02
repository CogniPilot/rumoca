within Rumoca.IO;
package Bytes "Binary file reads and one-based byte-buffer operations"
  constant String printable=" !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~";

  impure function fileSize = FileIO.fileSize "Length of a binary file in octets";
  impure function readRange = FileIO.readRange "Read octets starting at a zero-based offset";
  impure function readFile "Read a binary file into octets represented by Integers from 0 through 255"
    input String path;
    output Integer bytes[:];
  algorithm
    bytes:=readRange(path,0,fileSize(path));
    annotation(Documentation(info="<html>
<p>Read the whole file into an Integer vector with one element per byte. Use
<code>readRange</code> instead when only a header is needed. Both operations use the selected
file adapter.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Start at a one-based index and read one to four bytes. A Real can represent the full
unsigned 32-bit range exactly. Use <a href=\"modelica://Rumoca.IO.Bytes.number\">number</a>
when the result must fit a Modelica Integer.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Use for a length or offset that must fit in a Modelica Integer. For example,
<code>number({0,1},1,2)</code> returns 256. A value above the Integer limit raises an
assertion.</p>
<p>Load the Modelica Standard Library even for this in-memory example. The IO package extends
<code>Modelica.Icons.Package</code> and the range check reads
<code>Modelica.Constants.Integer_inf</code>. With <code>littleEndian=false</code> the same
bytes give 1.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply a one-based start and a byte count. Tabs and line breaks become spaces. Other bytes
must be printable ASCII. For example, <code>ascii({65,66,67},2,2)</code> returns BC. Use a
Unicode reader for other characters.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Convert printable ASCII to one integer per character without a trailing zero. For example,
the two characters AB become {65,66}. The result can supply a matrix name to the MAT
encoders.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Pass the unsigned bit pattern as a Real. For example, 1065353216 represents 1.0 in
binary32. This decoder accepts finite values. Assemble bytes in the correct order before
calling it.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply the high 32-bit word first and the low word second, regardless of file byte order.
For example, the pair 1072693248 and 0 decodes to 1.0. Only finite values are supported.</p>
</html>"));
  end float64;

  function real64 "Read one finite binary64 value from a byte buffer"
    input Integer bytes[:],first;
    input Boolean littleEndian=true;
    output Real value;
  algorithm
    value:=float64(unsignedValue(bytes,first+(if littleEndian then 4 else 0),4,littleEndian),
      unsignedValue(bytes,first+(if littleEndian then 0 else 4),4,littleEndian));
    annotation(Documentation(info="<html>
<p>Read eight bytes starting at a one-based index. The default is little-endian. Use
<code>littleEndian=false</code> for a big-endian buffer. The binary64 value must be
finite.</p>
</html>"));
  end real64;
  annotation(Documentation(info="<html>
<p>These examples require the Modelica Standard Library for the enclosing IO package and
integer limits. The byte arrays are supplied directly in the examples.</p>
<p>A file offset counts bytes from zero. Inside a returned vector, the first byte has index
one. For example, <a href=\"modelica://Rumoca.IO.Bytes.number\">number</a> reads the two
octets {1,2} as 513 with the default little-endian order. Set the last argument to false for
258.</p>
</html>"));
end Bytes;
