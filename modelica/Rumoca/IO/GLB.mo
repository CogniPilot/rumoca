within Rumoca.IO;
package GLB "Read embedded mesh and skin attributes from binary glTF 2.0"
  import B=Rumoca.IO.Bytes;
  import J=Rumoca.IO.JSON;
  record Document
    J.Document json;
    Integer binaryStart,binaryLength;
  end Document;
  function parse "Read the JSON chunk and locate the embedded binary buffer"
    input Integer bytes[:];
    output Document doc;
  protected
    Integer n=size(bytes,1),p=13,length,kind,bin=0,binSize=0;
    J.Document json;
  algorithm
    assert(n>=20 and B.ascii(bytes,1,4)=="glTF" and B.number(bytes,5,4)==2 and B.number(bytes,9,4)==n,"Invalid GLB 2 header");
    while p<=n loop
      assert(p<=n-7,"Truncated GLB chunk");
      length:=B.number(bytes,p,4);
      kind:=B.number(bytes,p+4,4);
      assert(mod(length,4)==0 and length<=n-p-7,"Invalid GLB chunk length");
      if p==13 then
        assert(kind==1313821514,"Expected initial JSON chunk");
        json:=J.parse(bytes[p+8:p+7+length]);
      elseif kind==5130562 then
        assert(bin==0,"Duplicate BIN chunk");
        bin:=p+8;binSize:=length;
      end if;
      p:=p+8+length;
    end while;
    doc:=Document(json,bin,binSize);
  end parse;
  function attribute "One-based accessor for a mesh primitive semantic such as POSITION or WEIGHTS_0"
    input Document doc;
    input Integer mesh,primitive;
    input String semantic;
    output Integer accessor;
  protected
    Integer m=J.item(doc.json,J.field(doc.json,1,"meshes"),mesh);
    Integer p=J.item(doc.json,J.field(doc.json,m,"primitives"),primitive);
    Integer a=J.field(doc.json,J.field(doc.json,p,"attributes"),semantic);
  algorithm
    assert(a>0,"Missing glTF attribute "+semantic);
    accessor:=1+J.natural(doc.json,a);
  end attribute;
  impure function metadata "Index an on-disk GLB without materializing its mesh and texture bytes"
    input String path;
    output Document doc;
  protected
    Integer sizeInBytes=FileIO.fileSize(path), header[20]=FileIO.readRange(path,0,20);
    Integer jsonLength=B.number(header,13,4),p,length,kind;
    Integer chunk[8];
  algorithm
    assert(B.ascii(header,1,4)=="glTF" and B.number(header,5,4)==2 and B.number(header,9,4)==sizeInBytes,"Invalid GLB header");
    assert(B.number(header,17,4)==1313821514 and mod(jsonLength,4)==0 and jsonLength<=sizeInBytes-20,"Invalid JSON chunk");
    doc.json:=J.parse(FileIO.readRange(path,20,jsonLength));
    doc.binaryStart:=0;
    doc.binaryLength:=0;
    p:=20+jsonLength;
    while p<sizeInBytes loop
      chunk:=FileIO.readRange(path,p,8);
      length:=B.number(chunk,1,4);
      kind:=B.number(chunk,5,4);
      assert(mod(length,4)==0 and length<=sizeInBytes-p-8,"Invalid GLB chunk");
      if kind==5130562 then
        assert(doc.binaryStart==0,"Duplicate BIN chunk");
        doc.binaryStart:=p+9;
        doc.binaryLength:=length;
      end if;
      p:=p+8+length;
    end while;
  end metadata;

  record Layout
    Integer first,rows,cols,width,stride,component;
    Boolean normalized;
  end Layout;
  function accessorLayout
    input Document doc;
    input Integer accessor;
    output Layout info;
  protected
    Integer start;
    Boolean normalized;
    Integer a=J.item(doc.json,J.field(doc.json,1,"accessors"),accessor);
    Integer vToken=J.field(doc.json,a,"bufferView");
    Integer v,off,length,rows,cols,step,width,component,p,norm;
    String layout;

  algorithm
    assert(vToken>0 and J.field(doc.json,a,"sparse")==0,"Expected dense accessor with a bufferView");
    v:=J.item(doc.json,J.field(doc.json,1,"bufferViews"),1+J.natural(doc.json,vToken));
    assert(doc.binaryStart>0 and J.natural(doc.json,J.field(doc.json,v,"buffer"))==0,"Expected embedded buffer");
    off:=J.natural(doc.json,J.field(doc.json,v,"byteOffset"));
    length:=J.natural(doc.json,J.field(doc.json,v,"byteLength"));
    assert(off<=doc.binaryLength-length,"Buffer view outside binary chunk");
    p:=J.field(doc.json,a,"type");
    layout:=B.ascii(doc.json.data,doc.json.first[p]+1,doc.json.last[p]-doc.json.first[p]-1);
    cols:=if layout=="SCALAR" then 1 elseif layout=="VEC2" then 2 elseif layout=="VEC3" then 3 elseif layout=="VEC4" then 4 elseif layout=="MAT4" then 16 else 0;
    component:=J.natural(doc.json,J.field(doc.json,a,"componentType"));
    width:=if component==5120 or component==5121 then 1 elseif component==5122 or component==5123 then 2 elseif component==5125 or component==5126 then 4 else 0;
    assert(cols>0 and width>0,"Unsupported glTF accessor layout");
    rows:=J.natural(doc.json,J.field(doc.json,a,"count"));
    step:=J.natural(doc.json,J.field(doc.json,v,"byteStride"),width*cols);
    p:=J.natural(doc.json,J.field(doc.json,a,"byteOffset"));
    assert(step>=width*cols and rows>=1 and p<=length-width*cols and rows-1<=div(length-p-width*cols,step),"Accessor outside buffer view");
    start:=doc.binaryStart+off+p;
    norm:=J.field(doc.json,a,"normalized");
    normalized:=if norm>0 then doc.json.data[doc.json.first[norm]]==116 else false;
    info:=Layout(start,rows,cols,width,step,component,normalized);
  end accessorLayout;

  function decode
    input Integer bytes[:];
    input Layout info;
    input Integer p;
    output Real values[info.rows,info.cols];
  protected
    Integer code,width=info.width,component=info.component,step=info.stride,rows=info.rows,cols=info.cols;
    Boolean normalized=info.normalized;
    Real value;
  algorithm
    values:=zeros(rows,cols);
    for i in 1:rows loop
      for j in 1:cols loop
        code:=p+(i-1)*step+(j-1)*width;
        value:=B.unsignedValue(bytes,code,width);
        if component==5126 then value:=B.float32(value);
        elseif component==5120 or component==5122 then
          if value>=2.0^(width*8-1) then value:=value-2.0^(width*8); end if;
          if normalized then value:=max(-1,value/(2.0^(width*8-1)-1)); end if;
        elseif normalized then
          value:=value/(2.0^(width*8)-1);
        end if;
        values[i,j]:=value;
      end for;
    end for;
  end decode;
  function readAccessor
    input Integer bytes[:];
    input Document doc;
    input Integer accessor;
    output Real values[:,:];
  protected
    Layout l=accessorLayout(doc,accessor);
  algorithm
    values:=decode(bytes,l,l.first);
  end readAccessor;

  impure function readFileAccessor "Read only the selected embedded accessor from disk"
    input String path;
    input Document doc;
    input Integer accessor;
    output Real values[:,:];
  protected
    Layout l=accessorLayout(doc,accessor);
  algorithm
    values:=decode(FileIO.readRange(path,l.first-1,(l.rows-1)*l.stride+l.cols*l.width),l,1);
  end readFileAccessor;
end GLB;
