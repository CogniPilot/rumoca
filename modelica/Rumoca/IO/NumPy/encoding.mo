within Rumoca.IO.NumPy;
function encoding "Validate a scalar dtype against the payload size"
  input Header h;
  input Integer length;
  output String kind;
  output Integer width;
  output Boolean little;
protected
  String order=Modelica.Utilities.Strings.substring(h.dtype,1,1);
  Integer n,next;
algorithm
  kind:=Modelica.Utilities.Strings.substring(h.dtype,2,2);
  (next,n):=Rumoca.IO.Text.scanInteger(Rumoca.IO.Bytes.asciiOctets(h.dtype),3,unsigned=true);
  assert(next>3 and next==Modelica.Utilities.Strings.length(h.dtype)+1,"Invalid NPY item size");
  assert(kind<>"U" or n<=div(Modelica.Constants.Integer_inf,4),"Unicode width overflow");
  width:=if kind=="U" then 4*n else n;
  assert((order=="<" or order==">" or order=="|" and width<=1) and
    (kind=="U" or kind=="f" and (n==4 or n==8) or kind=="b" and n==1 or
    (kind=="i" or kind=="u") and (n==1 or n==2 or n==4 or n==8)),"Unsupported NPY dtype "+h.dtype);
  little:=order<>">";
  assert(h.first-1<=length and ((width==0 and length==h.first-1) or
    (width>0 and div(length-h.first+1,max(1,width))==h.count and mod(length-h.first+1,max(1,width))==0)),"NPY payload does not match shape and dtype");
  annotation(Documentation(info="<html>
<p>Supply the header and total buffer length in bytes. The function checks the scalar type and
payload length against the element count. Unicode width is reported in bytes, four per code
point. The Boolean result indicates little-endian storage.</p>
</html>"));
end encoding;
