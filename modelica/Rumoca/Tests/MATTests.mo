within Rumoca.Tests;
model MATTests "MAT byte buffers, append semantics and a read-only source implemented in Modelica"
  package MemoryFiles "Read a fixed MAT record from memory"
    extends Rumoca.IO.PartialFileIO;
    constant Integer expected[72]={
      0,0,0,0, 2,0,0,0, 3,0,0,0, 0,0,0,0, 4,0,0,0, 70,70,84,0,
      0,0,0,0,0,0,240,63, 0,0,0,0,0,0,12,64,
      0,0,0,0,0,0,2,192, 0,0,0,0,0,0,192,63,
      0,0,0,0,0,0,0,0, 27,222,131,66,202,192,243,191};
    redeclare impure function extends fileSize
    algorithm
      length:=size(expected,1);
    end fileSize;
    redeclare impure function extends readRange
    algorithm
      bytes:={expected[offset+i] for i in 1:length};
    end readRange;
    annotation(Documentation(info="<html>
<p>This read-only test source returns a fixed 72-byte MAT record for a 2 by 3 matrix. Byte
offsets start at zero, so a read of length one at offset zero selects
<code>expected[1]</code>.</p>
</html>"));
  end MemoryFiles;
  package MemoryIO = Rumoca.IO(redeclare package FileIO = MemoryFiles)
    "Run matrix readers with an in-memory byte source"
    annotation(Documentation(info="<html>
<p>This instance of <a href=\"modelica://Rumoca.IO\">IO</a> binds the byte source to
<a href=\"modelica://Rumoca.Tests.MATTests.MemoryFiles\">MemoryFiles</a>. It exercises the
ordinary matrix readers against a fixed byte array without opening a local file.</p>
</html>"));
  function checkLayouts "Check replacement, level 5 tags, name padding and the compressed payload"
    import Rumoca.IO.Bytes;
    import Rumoca.IO.MAT;
    input Real matrix[:,:];
    output Boolean ok;
  protected
    Integer v4[:]=MAT.encodeRealMatrix("FFT",matrix);
    Integer appended[:]=MAT.appendRealMatrix(v4,"B",[42]);
    Integer v6[:]=MAT.encodeRealMatrix("FFT",matrix,"6");
    Integer v7[:]=MAT.encodeRealMatrix("FFT",matrix,"7");
    Integer second[:]=MAT.encodeRealMatrix("B",[42]);
    Integer third[:]=MAT.encodeRealMatrix("FFTa",[8]);
    Integer original[:]=cat(1,second,MemoryFiles.expected,third);
    Integer replaced[:]=MAT.appendRealMatrix(original,"FFT",[1]);
    Integer expected[:]=cat(1,second,third,MAT.encodeRealMatrix("FFT",[1]));
  algorithm
    assert(size(v4,1)==size(MemoryFiles.expected,1) and max(abs(v4-MemoryFiles.expected))==0,
      "Incorrect MAT header or binary64 column order");
    assert(size(appended,1)==102 and max(abs(appended[1:72]-MemoryFiles.expected))==0,
      "Append changed the existing record");
    assert(appended[93]==66 and Bytes.real64(appended,95)==42,"Missing second record");
    assert(max(abs(replaced-expected))==0,"Replacement must preserve both adjacent records");
    assert(size(v6,1)==240 and Bytes.ascii(v6,127,2)=="IM" and Bytes.number(v6,129,4)==14 and
      Bytes.number(v6,133,4)==104,"Invalid level 5 header or miMATRIX tag");
    assert(Bytes.ascii(v6,177,3)=="FFT" and sum(v6[180:184])==0 and Bytes.number(v6,185,4)==9 and
      max(abs(v6[193:240]-MemoryFiles.expected[25:72]))==0,"Invalid name, padding or double data");
    assert(size(v7,1)==259 and Bytes.number(v7,129,4)==15 and Bytes.number(v7,133,4)==123 and
      max(abs(Rumoca.IO.Deflate.inflate(v7[139:255],112)-v6[129:240]))==0,"Incorrect miCOMPRESSED record");
    ok:=true;
  end checkLayouts;
  discrete Boolean success;
algorithm
  when initial() then
    success:=checkLayouts([1,-2.25,0;3.5,0.125,-1.23456789]);
    assert(success,"Matrix layout check failed");
    assert(MemoryIO.Bytes.fileSize("memory://fixtures/matrix")==72,"Incorrect byte count");
    assert(max(abs(MemoryIO.Bytes.readRange("memory://fixtures/matrix",20,4)-{70,70,84,0}))==0,"Incorrect name bytes");
  end when;
  annotation(Documentation(info="<html>
<p>Compare the encoded v4 record against fixed bytes supplied by an in-memory file adapter.
The update test replaces the middle matrix, preserving its neighbours. The Level 5 checks also
inspect tag lengths and name padding.</p>
</html>"));
end MATTests;
