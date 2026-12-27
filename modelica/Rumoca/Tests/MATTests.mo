within Rumoca.Tests;
model MATTests "MAT v4 layout and a file transport implemented entirely in Modelica"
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
      assert(path=="memory://fixtures/matrix" and size(bytes,1)==size(expected,1),"Unexpected MAT destination or length");
      assert(max(abs(bytes-expected))==0,"Incorrect MAT header or binary64 column order");
      success:=true;
    end writeFile;
  end MemoryFiles;
  package MemoryIO = Rumoca.IO(redeclare package FileIO = MemoryFiles);
  discrete Boolean success;
algorithm
  when initial() then
    success:=MemoryIO.MAT.writeRealMatrix("memory://fixtures/matrix","FFT",[1,-2.25,0;3.5,0.125,-1.23456789]);
    assert(success,"In-memory write failed");
    assert(MemoryIO.Bytes.fileSize("memory://fixtures/matrix")==72,"Incorrect byte count");
    assert(max(abs(MemoryIO.Bytes.readRange("memory://fixtures/matrix",20,4)-{70,70,84,0}))==0,"Incorrect name bytes");
  end when;
end MATTests;
