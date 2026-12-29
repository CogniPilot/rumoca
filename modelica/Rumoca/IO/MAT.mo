within Rumoca.IO;
package MAT "Encode dense real matrices in MATLAB v4, v6 and v7 files"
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
    bytes:=cat(1,words({0,size(matrix,1),size(matrix,2),0,n+1}),name,{0},
      columnBytes(matrix,maxSize-21-n));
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
      bytes:=cat(1,level5Header(),compressedElement(element));
    else
      bytes:=cat(1,level5Header(),element);
    end if;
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
  end planLevel4Update;

  impure function writeRealMatrix "Create a MAT file or append to an existing dense real MAT v4 file"
    input String fileName;
    input String matrixName;
    input Real matrix[:,:];
    input Boolean append=false;
    input String format="4" "Version for a new file";
    output Boolean success;
  protected
    Integer bytes[:];
  algorithm
    if append then
      bytes:=appendRealMatrix(Bytes.readFile(fileName),matrixName,matrix);
    else
      bytes:=encodeRealMatrix(matrixName,matrix,format);
    end if;
    success:=FileIO.writeFile(fileName,bytes);
  end writeRealMatrix;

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

  function words "Little-endian 32-bit MAT fields"
    input Integer fields[:];
    output Integer bytes[4*size(fields,1)];
  protected
    Integer code;
  algorithm
    for i in 1:size(fields,1) loop
      code:=fields[i];
      assert(code>=0 and code<=maxSize,"Invalid MAT field");
      for j in 1:4 loop
        bytes[4*(i-1)+j]:=mod(code,256);
        code:=div(code,256);
      end for;
    end for;
  end words;

  function level5Header "Descriptive text, unused subsystem offset, version and byte order"
    output Integer bytes[128];
  protected
    constant Integer labelBytes[38]={
      77,65,84,76,65,66,32,53,46,48,32,77,65,84,45,102,105,108,101,44,
      32,67,114,101,97,116,101,100,32,98,121,32,82,117,109,111,99,97}
      "MATLAB 5.0 MAT-file, Created by Rumoca";
  algorithm
    bytes:=cat(1,labelBytes,fill(32,116-size(labelBytes,1)),fill(0,8),{0,1,73,77});
  end level5Header;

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
    bytes:=cat(1,words({14,48+n+padding+size(values,1),6,8,6,0,5,8,size(matrix,1),size(matrix,2),1,n}),
      name,fill(0,padding),words({9,size(values,1)}),values);
  end level5Matrix;

  function compressedElement "miCOMPRESSED elements have no trailing alignment padding"
    input Integer element[:];
    output Integer bytes[:];
  protected
    Integer payload[:]=Deflate.zlibStored(element);
  algorithm
    assert(size(payload,1)<=maxSize-136,"MAT v7 file is too large");
    bytes:=cat(1,words({15,size(payload,1)}),payload);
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
<p>Append reads an existing dense real v4 file through the selected byte transport. It validates the layout, replaces an existing matrix of the same name and preserves all other records before writing the complete buffer. The format argument selects the version for new files only.</p></html>"));
end MAT;
