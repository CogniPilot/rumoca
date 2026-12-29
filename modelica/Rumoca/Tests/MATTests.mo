within Rumoca.Tests;
model MATTests "MAT records, append semantics and a file transport implemented entirely in Modelica"
  package MemoryFiles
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
    redeclare impure function extends writeFile
    algorithm
      if path=="memory://fixtures/append" then
        assert(size(bytes,1)==102 and max(abs(bytes[1:72]-expected))==0,"Append changed the existing record");
        assert(bytes[93]==66 and Rumoca.IO.Bytes.real64(bytes,95)==42,"Missing second record");
      else
        assert(path=="memory://fixtures/matrix" and size(bytes,1)==size(expected,1),"Unexpected MAT destination or length");
        assert(max(abs(bytes-expected))==0,"Incorrect MAT header or binary64 column order");
      end if;
      success:=true;
    end writeFile;
  end MemoryFiles;
  package MemoryIO = Rumoca.IO(redeclare package FileIO = MemoryFiles);
  function checkLayouts "Check replacement, level 5 tags, name padding and the compressed payload"
    import Rumoca.IO.Bytes;
    import Rumoca.IO.MAT;
    input Real matrix[:,:];
    output Boolean ok;
  protected
    Integer v6[:]=MAT.encodeRealMatrix("FFT",matrix,"6");
    Integer v7[:]=MAT.encodeRealMatrix("FFT",matrix,"7");
    Integer second[:]=MAT.encodeRealMatrix("B",[42]);
    Integer third[:]=MAT.encodeRealMatrix("FFTa",[8]);
    Integer original[:]=cat(1,second,MemoryFiles.expected,third);
    Integer replaced[:]=MAT.appendRealMatrix(original,"FFT",[1]);
    Integer expected[:]=cat(1,second,third,MAT.encodeRealMatrix("FFT",[1]));
  algorithm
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
    success:=MemoryIO.MAT.writeRealMatrix("memory://fixtures/matrix","FFT",[1,-2.25,0;3.5,0.125,-1.23456789]);
    assert(success,"In-memory write failed");
    assert(checkLayouts([1,-2.25,0;3.5,0.125,-1.23456789]),"Matrix layout check failed");
    success:=MemoryIO.MAT.writeRealMatrix("memory://fixtures/append","B",[42],true);
    assert(success,"In-memory append failed");
    assert(MemoryIO.Bytes.fileSize("memory://fixtures/matrix")==72,"Incorrect byte count");
    assert(max(abs(MemoryIO.Bytes.readRange("memory://fixtures/matrix",20,4)-{70,70,84,0}))==0,"Incorrect name bytes");
  end when;
end MATTests;
