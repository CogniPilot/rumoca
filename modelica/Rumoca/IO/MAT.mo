within Rumoca.IO;
package MAT "Encode a dense Real matrix in MATLAB level 4 format"
  function encodeRealMatrix "One named MAT v4 matrix in little-endian column order"
    import S = Modelica.Utilities.Strings;
    input String matrixName "Nonempty printable ASCII name";
    input Real matrix[:,:] "Finite entries";
    output Integer bytes[:];
  protected
    Integer n=S.length(matrixName);
    Integer rows=size(matrix,1), cols=size(matrix,2);
    constant Integer maxSize=2147483647 "Largest signed 32-bit byte count";
    Integer header[5];
    Integer p,code;
  algorithm
    assert(n>0 and n<=maxSize-21,"Invalid MAT variable name length");
    assert(cols<=maxSize and rows<=div(div(maxSize-21-n,8),max(cols,1)),"MAT matrix is too large");
    // MOPT=0 specifies little-endian doubles in a full matrix. The name includes a trailing NUL.
    header:={0,rows,cols,0,n+1};
    bytes:=fill(0,21+n+8*rows*cols);
    for i in 1:5 loop
      code:=header[i];
      for j in 1:4 loop
        bytes[4*(i-1)+j]:=mod(code,256);
        code:=div(code,256);
      end for;
    end for;
    for i in 1:n loop
      code:=S.find(Bytes.printable,S.substring(matrixName,i,i));
      assert(code>0,"Expected a printable ASCII MAT variable name");
      bytes[20+i]:=code+31;
    end for;
    p:=21+n;
    for j in 1:cols loop
      for i in 1:rows loop
        bytes[p+1:p+8]:=binary64(matrix[i,j]);
        p:=p+8;
      end for;
    end for;
  end encodeRealMatrix;

  impure function writeRealMatrix "Overwrite a file with one MAT v4 matrix"
    input String fileName;
    input String matrixName;
    input Real matrix[:,:];
    input Boolean append=false;
    input String format="4";
    output Boolean success;
  algorithm
    assert(not append and format=="4","Only MAT v4 overwrite is supported");
    success:=FileIO.writeFile(fileName,encodeRealMatrix(matrixName,matrix));
  end writeRealMatrix;

protected
  function binary64 "Little-endian IEEE 754 encoding using exact powers of two"
    input Real value;
    output Integer bytes[8];
  protected
    Integer exponent=1023;
    Real x=abs(value),scale;
  algorithm
    if x<2.0^(-1022) then
      x:=x*2.0^1022;
      exponent:=0;
    else
      // Normalize without rounding log2 near powers of two.
      for shift in {512,256,128,64,32,16,8,4,2,1} loop
        scale:=2.0^shift;
        if x>=scale then
          x:=x/scale;
          exponent:=exponent+shift;
        elseif x<2/scale then
          x:=x*scale;
          exponent:=exponent-shift;
        end if;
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
end MAT;
