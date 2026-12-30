package Results
  type Kind = enumeration(NoFile, RegularFile, Directory, SpecialFile);
  impure function inspect
    input String path;
    output Kind status;
    external "C" status = ModelicaInternal_stat(path);
  end inspect;
  impure function release
    input String path;
    external "C" ModelicaStreams_closeFile(path);
  end release;
  impure function unlink
    input String path;
    external "C" ModelicaInternal_removeFile(path);
  end unlink;
  pure function fail
    input String message;
  algorithm
    assert(false, message, AssertionLevel.error);
  end fail;
  impure function say
    input String label;
    input String path="";
    external "C" ModelicaInternal_print(label,path);
  end say;
  impure function absolute
    input String relative;
    output String file;
    external "C" file = ModelicaInternal_fullPathName(relative);
  end absolute;
  impure function clear
    input String path;
  protected
    Kind kind = inspect(path);
  algorithm
    if kind == Kind.RegularFile then
      release(path);
      unlink(path);
    elseif kind == Kind.Directory then
      fail("directory " + path);
    elseif kind == Kind.SpecialFile then
      fail("invalid path " + path);
    end if;
  end clear;
  impure function store
    input String path;
    input String name;
    input Real data[:,:];
    input Boolean add = false;
    input String version="4";
    output Boolean ok;
    external "C" ok = ModelicaIO_writeRealMatrix(path,name,data,size(data,1),size(data,2),add,version);
  end store;
  function logAt
    input String path;
    input Real t;
    input Real heights[:];
    input Real phase[:]=fill(0.0,0);
    input String version="4";
    output Boolean ok;
  protected
    Integer n=size(heights,1);
    Real x;
    Real data[3*size(heights,1),if size(phase,1)==0 then 2 else 3];
  algorithm
    assert(size(phase,1)==0 or size(phase,1)==n,"length");
    clear(path);
    if size(phase,1)==n then
      for i in 1:n loop
        x := t*(i-1)/(n-1);
        data[1+3*(i-1):1+3*(i-1)+2,:] := [x,0,0; x,heights[i],phase[i]; x,0,0];
      end for;
    else
      for i in 1:n loop
        x := t*(i-1)/(n-1);
        data[1+3*(i-1):1+3*(i-1)+2,:] := [x,0; x,heights[i]; x,0];
      end for;
    end if;
    ok := store(path,"values",data,version=version);
    if ok then
      say("stored " + String(t) + " seconds at " + absolute(path));
    end if;
  end logAt;
end Results;
