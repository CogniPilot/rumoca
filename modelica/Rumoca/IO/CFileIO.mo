within Rumoca.IO;
package CFileIO "Read local binary files using the C standard library"
  extends PartialFileIO;

  redeclare impure function extends fileSize
    external "C" length=rumoca_bytes_size(path)
      annotation(Include="#include \"rumoca_bytes.h\"",IncludeDirectory="modelica://Rumoca/IO/Resources/Include");
  end fileSize;

  redeclare impure function extends readRange
    external "C" rumoca_bytes_read(path,offset,length,bytes)
      annotation(Include="#include \"rumoca_bytes.h\"",IncludeDirectory="modelica://Rumoca/IO/Resources/Include");
  end readRange;
end CFileIO;
