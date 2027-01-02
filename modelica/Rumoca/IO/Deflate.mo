within Rumoca.IO;
encapsulated package Deflate "RFC 1951 decoding and stored-block zlib encoding"
  import Modelica;
  import Rumoca.IO.BinaryFrames;
  constant Integer powers[16]={1,2,4,8,16,32,64,128,256,512,1024,2048,4096,8192,16384,32768};
  record Tree "Canonical Huffman decoding tables by code length"
    Integer counts[15],start[15],symbols[288];
    annotation(Documentation(info="<html>
<p>Each of the 15 count and start entries describes one code length. Start positions index the
symbol table from one, while the stored symbol numbers begin at zero.</p>
</html>"));
  end Tree;

  function zlibStored "Wrap bytes in an RFC 1950 stream using uncompressed DEFLATE blocks"
    input Integer data[:];
    output Integer bytes[:];
  protected
    Integer n=size(data,1);
    Integer blocks=max(1,div(n,65535)+(if mod(n,65535)==0 then 0 else 1));
    Integer used=0,p=3,count,octet;
    Integer a,b;
  algorithm
    assert(n<=2147483647-6-5*blocks,"zlib stream is too large");
    bytes:=fill(0,6+5*blocks+n);
    bytes[1:2]:=BinaryFrames.zlibHeader();
    for i in 1:blocks loop
      count:=min(65535,n-used);
      bytes[p:p+4]:=BinaryFrames.storedBlock(count,i==blocks);
      for j in 1:count loop
        octet:=data[used+j];
        assert(octet>=0 and octet<=255,"Invalid octet");
        bytes[p+4+j]:=octet;
      end for;
      p:=p+5+count;
      used:=used+count;
    end for;
    (a,b):=BinaryFrames.adler32(data,1,0);
    bytes[p:p+3]:=BinaryFrames.checksum(a,b);
    annotation(Documentation(info="<html>
<p>Split the octets into stored blocks of up to 65535 bytes and append an Adler-32 checksum.
The stream uses a block even for an empty input. The encoded size includes six wrapper bytes
and five bytes per block.</p>
</html>"));
  end zlibStored;

  function bits "Read a little-endian bit field at a zero-based offset"
    input Integer data[:],pos,n;
    output Integer value=0;
  algorithm
    assert(pos>=0 and div(pos+n+7,8)<=size(data,1),"Truncated DEFLATE stream");
    for i in 0:n-1 loop
      value:=value+powers[i+1]*mod(div(data[1+div(pos+i,8)],powers[1+mod(pos+i,8)]),2);
    end for;
    annotation(Documentation(info="<html>
<p>The bit position is zero-based within the stream. Within each octet the least significant
bit comes first. For example, the first three bits of byte 13 give 5. Request at most 16 bits
at once.</p>
</html>"));
  end bits;
  function tree "Construct a symbol table from code lengths"
    input Integer lengths[:];
    output Tree result;
  protected
    Integer counts[15],symbols[288],cursors[15],left=1;
  algorithm
    counts:=fill(0,15);
    cursors:=fill(1,15);
    symbols:=fill(0,288);
    for i in 1:size(lengths,1) loop
      if lengths[i]>0 then counts[lengths[i]]:=counts[lengths[i]]+1; end if;
    end for;
    for i in 1:15 loop
      left:=2*left-counts[i];
      assert(left>=0,"Oversubscribed Huffman tree");
      if i>1 then cursors[i]:=cursors[i-1]+counts[i-1]; end if;
    end for;
    for i in 1:size(lengths,1) loop
      if lengths[i]>0 then
        symbols[cursors[lengths[i]]]:=i-1;
        cursors[lengths[i]]:=cursors[lengths[i]]+1;
      end if;
    end for;
    result:=Tree(counts,cursors-counts,symbols);
    annotation(Documentation(info="<html>
<p>Supply one code length per symbol in symbol order. A zero length omits that symbol.
Positive lengths range from 1 through 15. The table holds up to 288 symbols and an
oversubscribed set raises an assertion.</p>
</html>"));
  end tree;
  function symbol "Decode a symbol and advance the bit position"
    input Integer data[:],pos;
    input Tree codes;
    output Integer value=-1,next=pos;
  protected
    Integer code=0,first=0;
  algorithm
    for i in 1:15 loop
      code:=2*code+bits(data,next,1);
      next:=next+1;
      if code>=first and code-first<codes.counts[i] then
        value:=codes.symbols[codes.start[i]+code-first];return;
      end if;
      first:=2*(first+codes.counts[i]);
    end for;
    assert(false,"Invalid Huffman code");
    annotation(Documentation(info="<html>
<p>Decode one symbol from the current bit position using a prepared code table. Use the
returned next position for the following read. An invalid code raises an assertion.</p>
</html>"));
  end symbol;
  function trees "Obtain literal and distance tables for a compressed block"
    input Integer data[:],pos,kind;
    output Tree literals,distances;
    output Integer next=pos;
  protected
    constant Integer order[19]={16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15};
    Integer nl,nd,nc,n=0,repeat,code,last=0,alphabet[19]=fill(0,19),lengths[320]=fill(0,320);
    Tree codes;
  algorithm
    if kind==1 then
      literals:=tree(cat(1,fill(8,144),fill(9,112),fill(7,24),fill(8,8)));
      distances:=tree(fill(5,32));return;
    end if;
    nl:=257+bits(data,next,5);nd:=1+bits(data,next+5,5);nc:=4+bits(data,next+10,4);
    assert(nl<=286,"Invalid literal alphabet");
    next:=next+14;
    for k in 1:nc loop
      alphabet[order[k]+1]:=bits(data,next,3);next:=next+3;
    end for;
    codes:=tree(alphabet);
    while n<nl+nd loop
      (code,next):=symbol(data,next,codes);
      if code<16 then last:=code;repeat:=1;
      elseif code==16 then
        assert(n>0,"Missing repeated code length");repeat:=3+bits(data,next,2);next:=next+2;
      elseif code==17 then last:=0;repeat:=3+bits(data,next,3);next:=next+3;
      else last:=0;repeat:=11+bits(data,next,7);next:=next+7;
      end if;
      assert(repeat<=nl+nd-n,"Too many code lengths");
      for k in 1:repeat loop n:=n+1;lengths[n]:=last;end for;
    end while;
    assert(lengths[257]>0,"Missing end of block symbol");
    literals:=tree(lengths[1:nl]);distances:=tree(lengths[nl+1:nl+nd]);
    annotation(Documentation(info="<html>
<p>Block kind 1 uses fixed codes without consuming table bits. Kind 2 reads the code lengths
from the stream. Keep the returned bit position with the literal and distance tables.</p>
</html>"));
  end trees;
  function inflate "Expand raw DEFLATE data to a specified length"
    input Integer data[:],length;
    output Integer bytes[length];
  protected
    constant Integer base[29]={3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,43,51,59,67,83,99,115,131,163,195,227,258};
    Integer pos=0,n=0,kind,done=0,code,run,extra,back;
    Tree literals,distances;
  algorithm
    assert(size(data,1)<div(Modelica.Constants.Integer_inf-32,8),"Compressed stream exceeds bit index range");
    while done==0 loop
      done:=bits(data,pos,1);kind:=bits(data,pos+1,2);pos:=pos+3;
      if kind==0 then
        pos:=8*div(pos+7,8);
        run:=bits(data,pos,16);
        assert(bits(data,pos+16,16)==65535-run and run<=length-n,"Invalid stored block");
        pos:=pos+32;
        assert(run<=size(data,1)-div(pos,8),"Truncated stored block");
        bytes[n+1:n+run]:=data[div(pos,8)+1:div(pos,8)+run];
        pos:=pos+8*run;n:=n+run;
      else
        assert(kind<=2,"Reserved DEFLATE block");
        (literals,distances,pos):=trees(data,pos,kind);
        while true loop
          (code,pos):=symbol(data,pos,literals);
          if code==256 then break;
          elseif code<256 then
            assert(n<length,"Inflated output exceeds size");n:=n+1;bytes[n]:=code;
          else
            assert(code<=285,"Reserved length code");
            extra:=if code==285 then 0 else max(0,div(code-261,4));
            run:=base[code-256]+bits(data,pos,extra);pos:=pos+extra;
            (code,pos):=symbol(data,pos,distances);
            assert(code<=29,"Reserved distance code");
            extra:=max(0,div(code,2)-1);
            back:=(if code<4 then code+1 else 1+(2+mod(code,2))*powers[1+extra])+bits(data,pos,extra);
            pos:=pos+extra;
            assert(back<=n and run<=length-n,"Invalid DEFLATE back reference");
            for k in 1:run loop n:=n+1;bytes[n]:=bytes[n-back]; end for;
          end if;
        end while;
      end if;
    end while;
    assert(n==length and div(pos+7,8)==size(data,1),"DEFLATE output or stream size mismatch");
    annotation(Documentation(info="<html>
<p>Pass a raw DEFLATE payload and its expected decoded byte count. The function checks both
the output length and consumed stream size. A complete zlib stream includes additional framing
and cannot be passed directly.</p>
</html>"));
  end inflate;
  annotation(Documentation(info="<html>
<p>The two directions use different framing. ZIP payloads use raw DEFLATE.
<a href=\"modelica://Rumoca.IO.Deflate.zlibStored\">zlibStored</a> creates an RFC 1950 wrapper
with uncompressed blocks, suitable for the MAT v7 encoder.</p>
</html>"));
end Deflate;
