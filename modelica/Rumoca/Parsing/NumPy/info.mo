within Rumoca.Parsing.NumPy;
function info "Decode the three fields in the NumPy header dictionary"
  import S=Modelica.Utilities.Strings;
  input Integer bytes[:];
  output Header metadata;
protected
  String s,quote,descr,flag;
  Integer pos,first,finish,n=0,total=1,next,extent;
  Integer dims[:] "Each axis occupies at least one character";
algorithm
  assert(size(bytes,1)>=10 and bytes[1]==147 and Rumoca.Parsing.Bytes.ascii(bytes,2,5)=="NUMPY","Invalid NPY signature");
  assert(bytes[7]>=1 and bytes[7]<=3 and bytes[8]==0,"Unsupported NPY version");
  next:=if bytes[7]==1 then 11 else 13;
  n:=Rumoca.Parsing.Bytes.number(bytes,9,next-9);
  assert(n>0 and n<=size(bytes,1)-next+1 and bytes[next+n-1]==10,"Invalid NPY header length");
  s:=Rumoca.Parsing.Bytes.ascii(bytes,next,n);
  first:=next+n;
  dims:=fill(0,Modelica.Utilities.Strings.count(s,",")+1);
  n:=0;
  pos:=valueStart(s,"descr");
  quote:=S.substring(s,pos,pos);
  assert(quote=="'" or quote=="\"","NumPy requires a scalar dtype descriptor");
  finish:=S.find(s,quote,pos+1);
  assert(finish>pos+1,"Incomplete NumPy dtype");
  descr:=S.substring(s,pos+1,finish-1);
  pos:=valueStart(s,"fortran_order");
  (flag,next):=S.scanIdentifier(s,pos);
  assert(flag=="True" or flag=="False","Invalid NumPy storage order");
  pos:=valueStart(s,"shape");
  assert(S.substring(s,pos,pos)=="(","Invalid NumPy shape tuple");
  pos:=S.Advanced.skipWhiteSpace(s,pos+1);
  while pos<=S.length(s) and S.substring(s,pos,pos)<>")" loop
    (extent,next):=S.scanInteger(s,pos,unsigned=true);
    assert(next>pos and extent>=0,"Invalid array dimension");
    assert(extent==0 or total<=div(Modelica.Constants.Integer_inf,max(1,extent)),"Array element count overflows Integer");
    total:=total*extent;
    n:=n+1;
    dims[n]:=extent;
    pos:=S.Advanced.skipWhiteSpace(s,next);
    assert(S.substring(s,pos,pos)=="," or S.substring(s,pos,pos)==")","Invalid NumPy shape separator");
    if S.substring(s,pos,pos)=="," then
      pos:=S.Advanced.skipWhiteSpace(s,pos+1);
    end if;
  end while;
  assert(pos<=S.length(s),"Unterminated NumPy shape");
  metadata:=Header(dims[1:n],first,descr,flag=="True",total);
protected
  function valueStart
    input String text,key;
    output Integer start;
  protected
    Integer k;
  algorithm
    k:=max(Modelica.Utilities.Strings.find(text,"'"+key+"'"),Modelica.Utilities.Strings.find(text,"\""+key+"\""));
    assert(k>0,"Missing NumPy header field "+key);
    start:=Modelica.Utilities.Strings.find(text,":",k+Modelica.Utilities.Strings.length(key)+2);
    assert(start>0,"Missing NumPy field value");
    start:=Modelica.Utilities.Strings.Advanced.skipWhiteSpace(text,start+1);
  end valueStart;
end info;
