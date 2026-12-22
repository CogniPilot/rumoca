within Rumoca;
package Parsing "Readers for structured data files"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html><p>Bytes.readRange takes a local path, a zero-based file offset and a byte count. The portable C adapter reads files with the C standard library. Buffer functions use one-based Modelica indices and accept arrays supplied by another host.</p>
<p>NumPy reads scalar numeric arrays and fixed-width Unicode strings. ZIP reads named members of single-disk archives with 32-bit central-directory sizes, stored or DEFLATE compression, and ASCII member names. It does not verify member CRCs.</p>
<p>GLB.metadata and GLB.readFileAccessor read metadata and individual dense embedded accessors from binary glTF 2.0. Supported layouts are SCALAR, VEC2, VEC3, VEC4 and MAT4. Sparse accessors, external buffers, image decoding and compressed mesh extensions are outside this reader.</p></html>"));
end Parsing;
