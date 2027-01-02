within Rumoca;
package IO "Read-only file access, text and structured data readers, and in-memory MAT v4, v6 and v7 encoding"
  extends Modelica.Icons.Package;
  replaceable package FileIO = CFileIO "Read-only source for file-backed readers" annotation(Documentation(info="<html>
<p>The default <a href=\"modelica://Rumoca.IO.CFileIO\">CFileIO</a> adapter reads local files.
Bind an implementation of <a href=\"modelica://Rumoca.IO.PartialFileIO\">PartialFileIO</a> to
read from another source. Offsets begin at zero and lengths count bytes, even though the
result array starts at index one.</p>
</html>")) constrainedby PartialFileIO;
  annotation(Documentation(info="<html>
<p>Load the Modelica Standard Library alongside Rumoca. This package extends
<code>Modelica.Icons.Package</code>, including when the example reads only a byte array.</p>
<p>Use <code>Rumoca.IO(redeclare package FileIO = MyFiles)</code> to select a byte source. The default adapter opens local files for reading only. <a href=\"modelica://Rumoca.IO.MAT.encodeRealMatrix\">MAT.encodeRealMatrix</a> returns a byte array. The calling application decides whether and where to save it.</p>
<p>File offsets are zero-based. Buffer functions use one-based Modelica indices and accept arrays supplied by another host. <a href=\"modelica://Rumoca.IO.Text\">Text</a> locates lines and scans tokens directly in these arrays.</p>
<p>To scan just one line, pass <code>first</code> and <code>endIndex=first+length-1</code> from <code>Text.lineRange</code>. The last index is inclusive. An empty line ends immediately before its start. Scanner results use positions in the original buffer, and a failed scan leaves the start position unchanged.</p>
<p>NumPy reads scalar numeric arrays and fixed-width Unicode strings. ZIP reads named members of single-disk archives with 32-bit central-directory sizes, stored or DEFLATE compression, and ASCII member names. It does not verify member CRCs.</p>
<p>GLB.metadata indexes binary glTF 2.0 scenes. Use GLB.entry with GLB.nodeInfo, GLB.primitiveInfo, GLB.skinInfo and GLB.materialInfo to follow one-based references. GLB.readImage returns the encoded payload of an embedded image. GLB.readFileAccessor decodes individual dense embedded accessors. Supported layouts are SCALAR, VEC2, VEC3, VEC4 and MAT4. Sparse accessors, external buffers, image decoding and compressed mesh extensions are outside this reader.</p></html>"));
end IO;
