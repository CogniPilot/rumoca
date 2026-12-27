within Rumoca.IO;
package ZIP "Read named members of single-disk ZIP archives"
  import B=Rumoca.IO.Bytes;
  record Entry
    Integer method,compressed,uncompressed,offset;
  end Entry;
  function directory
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
  end directory;
  function lookup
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
  end lookup;
  function dataOffset
    input Entry entry;
    input Integer header[:];
    output Integer offset;
  algorithm
    assert(size(header,1)==30 and B.number(header,1,4)==67324752 and B.number(header,9,2)==entry.method,"Invalid ZIP local header");
    offset:=entry.offset+30+B.number(header,27,2)+B.number(header,29,2);
  end dataOffset;
  function unpack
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
  end readMember;
end ZIP;
