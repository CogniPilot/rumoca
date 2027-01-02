within Rumoca.IO.NumPy;
function info "Decode the three fields in the NumPy header dictionary"
  import S=Modelica.Utilities.Strings;
  import T=Rumoca.IO.Text;
  input Integer bytes[:];
  output Header metadata;
protected
  String s,quote,descr,flag;
  Integer pos,first,finish,n=0,total=1,next,extent;
  Integer header[:],flagStart,flagLength;
  Integer dims[:] "Each axis occupies at least one character";
algorithm
  assert(size(bytes,1)>=10 and bytes[1]==147 and Rumoca.IO.Bytes.ascii(bytes,2,5)=="NUMPY","Invalid NPY signature");
  assert(bytes[7]>=1 and bytes[7]<=3 and bytes[8]==0,"Unsupported NPY version");
  next:=if bytes[7]==1 then 11 else 13;
  n:=Rumoca.IO.Bytes.number(bytes,9,next-9);
  assert(n>0 and n<=size(bytes,1)-next+1 and bytes[next+n-1]==10,"Invalid NPY header length");
  header:=bytes[next:next+n-1];
  s:=Rumoca.IO.Bytes.ascii(header,1,n);
  first:=next+n;
  dims:=fill(0,Modelica.Utilities.Strings.count(s,",")+1);
  n:=0;
  pos:=T.skipWhiteSpace(header,afterColon(s,"descr"));
  quote:=S.substring(s,pos,pos);
  assert(quote=="'" or quote=="\"","NumPy requires a scalar dtype descriptor");
  finish:=S.find(s,quote,pos+1);
  assert(finish>pos+1,"Incomplete NumPy dtype");
  descr:=S.substring(s,pos+1,finish-1);
  (,flagStart,flagLength):=T.scanIdentifier(header,afterColon(s,"fortran_order"));
  flag:=Rumoca.IO.Bytes.ascii(header,flagStart,flagLength);
  assert(flag=="True" or flag=="False","Invalid NumPy storage order");
  pos:=T.skipWhiteSpace(header,afterColon(s,"shape"));
  assert(S.substring(s,pos,pos)=="(","Invalid NumPy shape tuple");
  pos:=T.skipWhiteSpace(header,pos+1);
  while pos<=S.length(s) and S.substring(s,pos,pos)<>")" loop
    (next,extent):=T.scanInteger(header,pos,unsigned=true);
    assert(next>pos and extent>=0,"Invalid array dimension");
    assert(extent==0 or total<=div(Modelica.Constants.Integer_inf,max(1,extent)),"Array element count overflows Integer");
    total:=total*extent;
    n:=n+1;
    dims[n]:=extent;
    pos:=T.skipWhiteSpace(header,next);
    assert(S.substring(s,pos,pos)=="," or S.substring(s,pos,pos)==")","Invalid NumPy shape separator");
    if S.substring(s,pos,pos)=="," then
      pos:=T.skipWhiteSpace(header,pos+1);
    end if;
  end while;
  assert(pos<=S.length(s),"Unterminated NumPy shape");
  metadata:=Header(dims[1:n],first,descr,flag=="True",total);
protected
  function afterColon
    input String text,key;
    output Integer start;
  protected
    Integer k;
  algorithm
    k:=max(Modelica.Utilities.Strings.find(text,"'"+key+"'"),Modelica.Utilities.Strings.find(text,"\""+key+"\""));
    assert(k>0,"Missing NumPy header field "+key);
    start:=Modelica.Utilities.Strings.find(text,":",k+Modelica.Utilities.Strings.length(key)+2);
    assert(start>0,"Missing NumPy field value");
    start:=start+1;
  end afterColon;
  annotation(Documentation(info="<html>
<p>Pass the complete NPY buffer, including its signature and header. Versions 1.0, 2.0 and 3.0
use different header conventions. The returned
<a href=\"modelica://Rumoca.IO.NumPy.Header\">Header</a> identifies the element type, shape
and first payload byte.</p>
</html>"));
end info;
