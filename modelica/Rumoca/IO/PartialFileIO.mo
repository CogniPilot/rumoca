within Rumoca.IO;
partial package PartialFileIO "Byte transport with zero-based file offsets and octets in 0 through 255"
  replaceable partial impure function fileSize "Length of a binary file in octets"
    input String path;
    output Integer length;
  end fileSize;

  replaceable partial impure function readRange "Read length octets starting at a zero-based offset"
    input String path;
    input Integer offset(min=0),length(min=0);
    output Integer bytes[length];
  end readRange;

  replaceable partial impure function writeFile "Replace a file with the supplied octets or raise an error"
    input String path;
    input Integer bytes[:];
    output Boolean success;
  end writeFile;
end PartialFileIO;
