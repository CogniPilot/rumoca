within Rumoca.Tests;
model MATFrameTests "MAT and stored-block framing with a three-byte name"
  import F=Rumoca.IO.BinaryFrames;
  Integer name[3]={65,66,67};
  Integer four[24]=F.level4Prefix(name,3,2);
  Integer five[64]=F.level5Prefix(name,3,2);
  Integer fileHeader[128]=F.level5Header();
  Integer zlib[2]=F.zlibHeader();
  Integer tag[8]=F.compressedTag(14);
  Integer blockData[5]=F.storedBlock(3,true);
  Integer a,b;
  Integer check[4]=F.checksum(a,b);
equation
  (a,b)=F.adler32(name,1,0);
  assert(four[5]==3 and four[9]==2 and four[17]==4 and four[21]==65 and four[24]==0,
    "Incorrect MAT v4 prefix");
  assert(five[5]==104 and five[33]==3 and five[37]==2 and five[61]==48 and
    fileHeader[127]==73 and tag[1]==15 and tag[5]==14,"Incorrect MAT level 5 framing");
  assert(zlib[1]==120 and zlib[2]==1 and blockData[1]==1 and blockData[4]==252 and
    a==199 and b==397 and check[1]==1 and check[2]==141 and check[4]==199,
    "Incorrect stored block or Adler-32");
end MATFrameTests;
