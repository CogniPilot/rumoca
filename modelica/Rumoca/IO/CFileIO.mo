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
  annotation(Documentation(info="<html>
<p>This adapter implements <a href=\"modelica://Rumoca.IO.PartialFileIO\">PartialFileIO</a>
with external C functions. Translation requires support for external C and the bundled
rumoca_bytes.h header. Paths refer to files available to the process performing the read.</p>
</html>"));
end CFileIO;
