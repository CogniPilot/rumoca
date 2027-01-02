within Rumoca.IO;
package MAT "Encode dense real matrices as MATLAB v4, v6 and v7 byte buffers"
  function encodeRealMatrix "Build a single-matrix MAT file without file access"
    input String matrixName "Nonempty printable ASCII name";
    input Real matrix[:,:] "Finite entries";
    input String format="4" "MATLAB version 4, 6 or 7";
    output Integer bytes[:];
  protected
    Integer name[:]=Bytes.asciiOctets(matrixName);
  algorithm
    assert(format=="4" or format=="6" or format=="7","Unsupported MAT format");
    if format=="4" then
      bytes:=encodeLevel4(name,matrix);
    else
      bytes:=encodeLevel5(name,matrix,format=="7");
    end if;
    annotation(Documentation(info="<html>
<p>Pass a nonempty printable ASCII name and a two-dimensional array. For example,
<code>encodeRealMatrix(&quot;x&quot;,[1,2; 3,4])</code> yields 54 bytes in the default v4
format. The data order is 1, 3, 2, 4. A vector must be shaped as a row or column first.</p>
</html>"));
  end encodeRealMatrix;

  function encodeLevel4 "Encode one dense MAT v4 record from the name octets and matrix"
    input Integer name[:] "Nonempty printable ASCII variable name";
    input Real matrix[:,:] "Finite entries";
    output Integer bytes[:];
  protected
    Integer n=size(name,1);
  algorithm
    assert(validName(name) and n<=maxSize-21,"Expected a nonempty printable ASCII MAT variable name");
    // MOPT=0 selects little-endian doubles. The name includes a trailing NUL.
    bytes:=cat(1,BinaryFrames.level4Prefix(name,size(matrix,1),size(matrix,2)),
      columnBytes(matrix,maxSize-21-n));
    annotation(Documentation(info="<html>
<p>Supply the matrix name as printable ASCII bytes without the final zero. A matrix with m
rows and n columns uses 21 bytes plus the name length and 8mn data bytes. The result is a
single little-endian v4 record.</p>
</html>"));
  end encodeLevel4;

  function encodeLevel5 "Encode a MAT v6 or v7 file from the name octets and matrix"
    input Integer name[:] "Nonempty printable ASCII variable name";
    input Real matrix[:,:] "Finite entries";
    input Boolean compressed=false "Use an miCOMPRESSED element for version 7";
    output Integer bytes[:];
  protected
    Integer element[:]=level5Matrix(name,matrix);
  algorithm
    if compressed then
      bytes:=cat(1,BinaryFrames.level5Header(),compressedElement(element));
    else
      bytes:=cat(1,BinaryFrames.level5Header(),element);
    end if;
    annotation(Documentation(info="<html>
<p>Supply name octets and finite matrix values. The default writes a v6 buffer. With
<code>compressed=true</code> the v7 element uses a stored-block zlib stream, so payloads can
grow.</p>
</html>"));
  end encodeLevel5;

  function appendRealMatrix "Add or replace a matrix in a little-endian dense real MAT v4 buffer"
    input Integer original[:];
    input String matrixName;
    input Real matrix[:,:];
    output Integer bytes[:];
  protected
    Integer addition[:],first,last;
  algorithm
    (addition,first,last):=planLevel4Update(original,Bytes.asciiOctets(matrixName),matrix);
    bytes:=cat(1,original[1:first],original[last+1:size(original,1)],addition);
    annotation(Documentation(info="<html>
<p>Use a little-endian dense real v4 buffer. A matrix with the same name is replaced by
appending its new record after the retained data. This function returns the updated bytes and
leaves the source file untouched.</p>
</html>"));
  end appendRealMatrix;

  function planLevel4Update "Validate the whole v4 file and locate the record to remove before appending"
    input Integer original[:];
    input Integer name[:];
    input Real matrix[:,:];
    output Integer addition[:] "Encoded record to append";
    output Integer first "Zero-based start of the old record, or the end of the buffer";
    output Integer last "Exclusive end of the old record";
  protected
    Integer total=size(original,1);
    Integer offset=0,next;
    Boolean matches;
  algorithm
    assert(total>0,"Expected an existing MAT v4 file");
    addition:=encodeLevel4(name,matrix);
    first:=total;
    last:=total;
    // Each complete record starts with five 32-bit words and a terminated name.
    while total-offset>=22 loop
      (next,matches):=level4Entry(original,offset,name);
      if matches then
        assert(first==total,"Duplicate MAT variable name");
        first:=offset;
        last:=next;
      end if;
      offset:=next;
    end while;
    assert(offset==total,"Truncated MAT v4 header");
    assert(total-(last-first)<=maxSize-size(addition,1),"MAT file is too large");
    annotation(Documentation(info="<html>
<p>The original buffer must contain an existing v4 file. The two returned positions delimit a
zero-based, half-open byte range to remove. If the name is new, both positions equal the
original length. Append the encoded addition after retaining the other records.</p>
</html>"));
  end planLevel4Update;

protected
  constant Integer maxSize=2147483647 "Largest signed 32-bit byte count";

  function validName "Require at least one printable ASCII octet"
    input Integer name[:];
    output Boolean valid=size(name,1)>0;
  algorithm
    for i in 1:size(name,1) loop
      valid:=valid and name[i]>=32 and name[i]<=126;
    end for;
  end validName;

  function level4Entry "Validate a record at a zero-based offset before advancing past its payload"
    input Integer bytes[:],offset;
    input Integer name[:];
    output Integer next;
    output Boolean matches;
  protected
    Integer remaining=size(bytes,1)-offset;
    Integer rows,cols,n;
  algorithm
    assert(offset>=0 and offset<=size(bytes,1)-21,"Truncated MAT v4 header");
    assert(Bytes.number(bytes,offset+1,4)==0 and Bytes.number(bytes,offset+13,4)==0,
      "Append requires a little-endian MAT v4 file with dense real double matrices");
    rows:=Bytes.number(bytes,offset+5,4);
    cols:=Bytes.number(bytes,offset+9,4);
    n:=Bytes.number(bytes,offset+17,4);
    if n>1 and n<=size(bytes,1)-offset-20 then
      next:=offset+20+n;
      assert(bytes[next]==0,"Missing MAT v4 name terminator");
      for i in offset+21:next-1 loop
        assert(bytes[i]>=32 and bytes[i]<=126,"Expected a printable ASCII MAT variable name");
      end for;
      matches:=size(name,1)==n-1;
      if matches then
        for i in 1:n-1 loop
          matches:=matches and bytes[offset+20+i]==name[i];
        end for;
      end if;
      if cols==0 or rows<=div(div(remaining-20-n,8),max(cols,1)) then
        next:=next+8*(rows*cols);
      else
        assert(false,"Truncated MAT v4 payload");
      end if;
    else
      assert(false,"Invalid MAT v4 name length");
    end if;
  end level4Entry;

  function level5Matrix "miMATRIX with flags, dimensions, padded name and real data"
    input Integer name[:];
    input Real matrix[:,:];
    output Integer bytes[:];
  protected
    Integer n=size(name,1);
    Integer padding=mod(8-mod(n,8),8);
    Integer values[:]=columnBytes(matrix,maxSize-128-56-padding-n);
  algorithm
    assert(validName(name),"Expected a nonempty printable ASCII MAT variable name");
    bytes:=cat(1,BinaryFrames.level5Prefix(name,size(matrix,1),size(matrix,2)),values);
  end level5Matrix;

  function compressedElement "miCOMPRESSED elements have no trailing alignment padding"
    input Integer element[:];
    output Integer bytes[:];
  protected
    Integer payload[:]=Deflate.zlibStored(element);
  algorithm
    assert(size(payload,1)<=maxSize-136,"MAT v7 file is too large");
    bytes:=cat(1,BinaryFrames.compressedTag(size(payload,1)),payload);
  end compressedElement;

  function columnBytes "Place each binary64 element in MATLAB column order"
    input Real matrix[:,:];
    input Integer capacity;
    output Integer bytes[:];
  protected
    Integer rows=size(matrix,1),cols=size(matrix,2),p=0;
  algorithm
    assert(capacity>=0 and rows<=maxSize and cols<=maxSize and
      (cols==0 or rows<=div(div(capacity,8),max(cols,1))),"MAT matrix is too large");
    bytes:=fill(0,8*(rows*cols));
    for j in 1:cols loop
      for i in 1:rows loop
        bytes[p+1:p+8]:=binary64(matrix[i,j]);
        p:=p+8;
      end for;
    end for;
  end columnBytes;

  function binary64 "Little-endian IEEE 754 encoding using exact powers of two"
    input Real value;
    output Integer bytes[8];
  protected
    Integer exponent=1023,shift=512;
    Real x=abs(value),scale;
  algorithm
    if x<2.0^(-1022) then
      x:=x*2.0^1022;
      exponent:=0;
    else
      // Normalize without rounding log2 near powers of two.
      for step in 1:10 loop
        scale:=2.0^shift;
        if x>=scale then
          x:=x/scale;
          exponent:=exponent+shift;
        elseif x<2/scale then
          x:=x*scale;
          exponent:=exponent-shift;
        end if;
        shift:=div(shift,2);
      end for;
      assert(x>=1 and x<2,"Expected a finite binary64 value");
      x:=x-1;
    end if;
    bytes[8]:=div(exponent,16)+(if value<0 then 128 else 0);
    x:=16*x;
    bytes[7]:=16*mod(exponent,16)+integer(x);
    for i in 6:-1:1 loop
      x:=256*(x-floor(x));
      bytes[i]:=integer(x);
    end for;
  end binary64;
  annotation(Documentation(info="<html><p>All versions use little-endian binary64 values in column order. Version 6 writes a level 5 matrix element. Version 7 wraps it in a zlib stream with stored blocks, preserving the data without reducing its size.</p>
<p><code>encodeRealMatrix</code> returns an Integer array of octets. <code>appendRealMatrix</code> validates a supplied dense real v4 buffer and returns a new buffer. It replaces a matrix of the same name and preserves all other records. Neither operation accesses a file.</p></html>"));
end MAT;
