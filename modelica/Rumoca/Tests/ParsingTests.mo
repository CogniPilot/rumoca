within Rumoca.Tests;
model ParsingTests "Stored, fixed and dynamic Huffman blocks with overlapping back references"
  import Rumoca.Parsing.Deflate.inflate;
protected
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
  assert(max(abs(inflate({1,4,0,251,255,0,13,10,255},4)-{0,13,10,255}))==0,"Stored binary octets changed");
  assert(max(abs(inflate(fixed,96)-expected))==0,"Invalid fixed Huffman output");
  assert(max(abs(inflate(dynamic,96)-expected))==0,"Invalid dynamic Huffman output");
end ParsingTests;
