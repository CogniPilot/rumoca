within Rumoca.IO;
partial package PartialFileIO "Read-only byte access with zero-based file offsets and octets in 0 through 255"
  replaceable partial impure function fileSize "Length of a binary file in octets"
    input String path;
    output Integer length;
    annotation(Documentation(info="<html>
<p>Return the full byte count for the same path that <code>readRange</code> will open. For a
nonempty file the final valid byte offset is one less than this length.</p>
</html>"));
  end fileSize;

  replaceable partial impure function readRange "Read length octets starting at a zero-based offset"
    input String path;
    input Integer offset(min=0),length(min=0);
    output Integer bytes[length];
    annotation(Documentation(info="<html>
<p>Return exactly <code>length</code> octets. For example, offset 1 and length 2 select the
second and third bytes of a file. The first returned byte is at index 1.</p>
</html>"));
  end readRange;
  annotation(Documentation(info="<html>
<p>Implement both impure functions to supply a different read-only byte source. File offsets
start at zero. The returned Integer vector starts at index one and each element represents one
octet in the range 0 through 255.</p>
</html>"));
end PartialFileIO;
