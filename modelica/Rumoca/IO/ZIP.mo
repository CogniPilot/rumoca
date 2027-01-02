within Rumoca.IO;
package ZIP "Read named members of single-disk ZIP archives"
  import B=Rumoca.IO.Bytes;
  record Entry "Compression method, sizes and local header offset"
    Integer method,compressed,uncompressed,offset;
    annotation(Documentation(info="<html>
<p>The offset locates the local header in bytes from the start of the archive. The two lengths
describe the stored payload and its decoded size. Use
<a href=\"modelica://Rumoca.IO.ZIP.dataOffset\">dataOffset</a> to skip the variable-length
name and extra fields.</p>
</html>"));
  end Entry;
  function directory "Locate the central directory from the end of a ZIP file"
    input Integer tail[:],fileSize;
    output Integer offset,length;
  protected
    Integer p;
  algorithm
    for i in 0:size(tail,1)-22 loop
      p:=size(tail,1)-21-i;
      if tail[p]==80 and tail[p+1]==75 and tail[p+2]==5 and tail[p+3]==6 and
        B.number(tail,p+20,2)==i then
        assert(B.number(tail,p+4,4)==0,"Multi-disk ZIP unsupported");
        offset:=B.number(tail,p+16,4);length:=B.number(tail,p+12,4);
        assert(offset<=fileSize-length-22,"Invalid ZIP directory");return;
      end if;
    end for;
    offset:=0;length:=0;assert(false,"Missing ZIP directory");
    annotation(Documentation(info="<html>
<p>Supply the archive tail including its end record and comment, plus the entire file size.
The returned zero-based offset and byte count locate the central directory. A multi-disk
header raises an assertion.</p>
</html>"));
  end directory;
  function lookup "Find an entry by its exact archive name"
    input Integer data[:];
    input String name;
    output Entry entry;
  protected
    Integer p=1,n,step;
  algorithm
    while p<=size(data,1) loop
      assert(p<=size(data,1)-45 and B.number(data,p,4)==33639248,"Invalid central directory entry");
      n:=B.number(data,p+28,2);
      step:=46+n+B.number(data,p+30,2)+B.number(data,p+32,2);
      assert(step<=size(data,1)-p+1,"Truncated directory entry");
      if B.ascii(data,p+46,n)==name then
        assert(mod(B.number(data,p+8,2),2)==0,"Encrypted member unsupported");
        entry:=Entry(B.number(data,p+10,2),B.number(data,p+20,4),B.number(data,p+24,4),B.number(data,p+42,4));return;
      end if;
      p:=p+step;
    end while;
    entry:=Entry(0,0,0,0);assert(false,"Missing ZIP member "+name);
    annotation(Documentation(info="<html>
<p>Search the central directory bytes using the exact member name. The result describes the
selected entry and its local header position. Missing names and encrypted members raise
assertions.</p>
</html>"));
  end lookup;
  function dataOffset "Skip the local header to locate a member payload"
    input Entry entry;
    input Integer header[:];
    output Integer offset;
  algorithm
    assert(size(header,1)==30 and B.number(header,1,4)==67324752 and B.number(header,9,2)==entry.method,"Invalid ZIP local header");
    offset:=entry.offset+30+B.number(header,27,2)+B.number(header,29,2);
    annotation(Documentation(info="<html>
<p>Supply the fixed 30-byte local header and the matching directory entry. The result is a
zero-based archive offset after the variable-length name and extra fields. Add one before
indexing a Modelica byte vector.</p>
</html>"));
  end dataOffset;
  function unpack "Decode one stored or DEFLATE member"
    input Entry entry;
    input Integer data[:];
    output Integer bytes[:];
  algorithm
    if entry.method==0 then
      assert(size(data,1)==entry.uncompressed,"Stored member length mismatch");
      bytes:=data;
    else
      assert(entry.method==8,"Unsupported ZIP compression method");
      bytes:=Deflate.inflate(data,entry.uncompressed);
    end if;
    annotation(Documentation(info="<html>
<p>Supply only the compressed payload for one entry. Method 0 copies stored bytes after a
length check. Method 8 expands a raw DEFLATE stream. This step does not verify the archive
checksum.</p>
</html>"));
  end unpack;
  function member "Extract an entry by exact filename from an in-memory archive"
    input Integer archive[:];
    input String name;
    output Integer bytes[:];
  protected
    Integer off,length,n=size(archive,1);
    Entry entry;
  algorithm
    (off,length):=directory(archive[max(1,n-65556):n],n);
    entry:=lookup(archive[off+1:off+length],name);
    assert(entry.offset<=n-30,"Invalid member offset");
    off:=dataOffset(entry,archive[entry.offset+1:entry.offset+30]);
    assert(off<=n-entry.compressed,"Member exceeds archive");
    bytes:=unpack(entry,archive[off+1:off+entry.compressed]);
    annotation(Documentation(info="<html>
<p>Supply the complete archive and an exact filename. To read an NPZ array called x, extract
<code>x.npy</code> and pass its bytes to <a href=\"modelica://Rumoca.IO.NumPy.info\">info</a>
and the appropriate numeric reader.</p>
</html>"));
  end member;
  impure function readMember "Read only the directory and the requested member from disk"
    input String path,name;
    output Integer bytes[:];
  protected
    Integer n=FileIO.fileSize(path),tail=min(n,65557),off,length;
    Entry entry;
  algorithm
    (off,length):=directory(FileIO.readRange(path,n-tail,tail),n);
    entry:=lookup(FileIO.readRange(path,off,length),name);
    off:=dataOffset(entry,FileIO.readRange(path,entry.offset,30));
    bytes:=unpack(entry,FileIO.readRange(path,off,entry.compressed));
    annotation(Documentation(info="<html>
<p>Use the path and exact member name to read a selected array from a large archive. The
adapter reads directory and header information and the chosen payload. The returned vector
holds the decoded bytes.</p>
</html>"));
  end readMember;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.IO.ZIP.member\">member</a> for an archive already in memory
or <a href=\"modelica://Rumoca.IO.ZIP.readMember\">readMember</a> for file access. Supply an
exact ASCII entry name including any directories. Only single-disk archives with 32-bit sizes
and stored or DEFLATE entries are supported. CRCs are not checked.</p>
</html>"));
end ZIP;
