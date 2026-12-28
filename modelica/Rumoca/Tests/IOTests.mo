within Rumoca.Tests;
model IOTests "Byte-buffer readers, stored zlib output and DEFLATE input"
  import B=Rumoca.IO.Bytes;
  import N=Rumoca.IO.NumPy;
  import J=Rumoca.IO.JSON;
  import Rumoca.IO.Deflate.inflate;
  import Rumoca.IO.Deflate.zlibStored;
protected
  function checkHeader "Read a little-endian Fortran-order array from its bytes"
    input Integer data[:];
    output Boolean ok;
  protected
    Integer fields[:]=B.asciiOctets("{'descr': '<i2', 'fortran_order': True, 'shape': ( 2, 2 ), }");
    Integer bytes[:]=cat(1,{147,78,85,77,80,89,1,0,118,0},fields,fill(32,117-size(fields,1)),{10},data);
    N.Header h=N.info(bytes);
    Integer values[:]=N.readInteger(bytes);
  algorithm
    assert(h.first==129 and h.fortranOrder and h.count==4 and h.dtype=="<i2","Incorrect NumPy metadata");
    assert(size(h.shape,1)==2 and max(abs(h.shape-{2,2}))==0,"Incorrect NumPy shape");
    ok:=max(abs(values-{-2,300,0,1}))==0;
  end checkHeader;

  function checkJSON
    input Integer bytes[:];
    output Boolean ok;
  protected
    J.Document doc=J.parse(bytes);
  algorithm
    ok:=J.natural(doc,J.field(doc,1,"count"))==1024 and J.natural(doc,J.field(doc,1,"missing"),7)==7;
  end checkJSON;

  function checkBlockBoundary "A full non-final block, one final octet and a checksum over both"
    input Integer octet;
    output Boolean ok;
  protected
    Integer bytes[:]=zlibStored(fill(octet,65536));
  algorithm
    assert(size(bytes,1)==65552 and max(abs(bytes[3:7]-{0,255,255,0,0}))==0,"Incorrect full block");
    assert(max(abs(bytes[65543:65548]-{1,1,0,254,255,octet}))==0,"Incorrect final block");
    ok:=max(abs(bytes[65549:65552]-{17,103,2,44}))==0;
  end checkBlockBoundary;
  constant Boolean validJSON=checkJSON(B.asciiOctets("{\"count\": 1024}"));
  constant Boolean validHeader=checkHeader({254,255,44,1,0,0,1,0});
  constant Integer expected[96]={if mod(i,5)==0 then mod(i,37) else mod(i,7) for i in 0:95};
  constant Integer fixed[64]={99,96,100,98,102,97,101,99,96,100,226,2,81,252,32,158,8,144,
    199,44,9,18,148,3,201,41,131,148,48,131,148,112,128,148,240,130,
    148,8,129,148,136,131,148,200,128,148,40,130,148,48,130,148,176,129,
    148,112,131,148,8,128,148,136,2,0};
  constant Integer dynamic[60]={21,202,209,10,0,17,20,132,97,199,65,34,173,68,82,82,218,247,
    127,199,221,255,106,154,153,207,136,85,231,131,17,155,136,135,214,255,
    166,139,241,240,189,16,133,68,72,129,52,200,132,108,200,133,8,36,
    64,50,164,66,198,7};
initial algorithm
  assert(validJSON,"JSON integer or fallback");
  assert(validHeader,"Incorrect NumPy integer payload");
  assert(max(abs(inflate({1,4,0,251,255,0,13,10,255},4)-{0,13,10,255}))==0,"Stored binary octets changed");
  assert(max(abs(inflate(fixed,96)-expected))==0,"Invalid fixed Huffman output");
  assert(max(abs(inflate(dynamic,96)-expected))==0,"Invalid dynamic Huffman output");
  assert(max(abs(zlibStored({0,13,10,255})-{120,1,1,4,0,251,255,0,13,10,255,1,62,1,23}))==0,
    "Invalid stored block or Adler-32 trailer");
  assert(max(abs(zlibStored(fill(0,0))-{120,1,1,0,0,255,255,0,0,0,1}))==0,"Invalid empty zlib stream");
  assert(checkBlockBoundary(37),"Incorrect checksum across stored blocks");
end IOTests;
