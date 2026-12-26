within Rumoca.Parsing;
package SPK "Read DAF/SPK segment summaries and little- or big-endian type 2 records"
  import B=Rumoca.Parsing.Bytes;
  constant Integer summaryBytes=1024;
  constant Integer wordBytes=8;

  record Header
    Boolean littleEndian;
    Integer firstSummary,lastSummary,fileBytes;
  end Header;

  record Segment
    Real firstEpoch,lastEpoch "TDB seconds from J2000";
    Integer target,center,frame,dataType;
    Integer firstWord,lastWord "One-based inclusive DAF word addresses";
  end Segment;

  constant Segment emptySegment=Segment(0,0,0,0,0,0,0,0);

  record Directory
    Real startEpoch,interval "First record epoch and fixed interval, in TDB seconds";
    Integer wordsPerRecord,recordCount;
  end Directory;

  function header "Decode the DAF file record"
    input Integer bytes[:],fileBytes;
    output Header value;
  protected
    String format;
  algorithm
    assert(size(bytes,1)==summaryBytes and mod(fileBytes,summaryBytes)==0,"Invalid DAF file record");
    assert(B.ascii(bytes,1,8)=="DAF/SPK ","Expected a DAF/SPK kernel");
    format:=B.ascii(bytes,89,8);
    assert(format=="LTL-IEEE" or format=="BIG-IEEE","Unsupported DAF binary format");
    value.littleEndian:=format=="LTL-IEEE";
    assert(B.number(bytes,9,4,value.littleEndian)==2 and B.number(bytes,13,4,value.littleEndian)==6,
      "Unsupported SPK summary shape");
    value.firstSummary:=B.number(bytes,77,4,value.littleEndian);
    value.lastSummary:=B.number(bytes,81,4,value.littleEndian);
    value.fileBytes:=fileBytes;
    assert(value.firstSummary>=2 and value.firstSummary<=value.lastSummary and
      value.lastSummary<div(fileBytes,summaryBytes),"Invalid DAF summary bounds");
  end header;

  function summaries "Read the links and all segment descriptions from one summary record"
    input Integer bytes[:];
    input Header file;
    output Integer next,previous;
    output Real epochs[:,2] "Start and end TDB epochs";
    output Integer descriptors[:,6] "Target, center, frame, data type and inclusive word addresses";
  protected
    Integer count,p;
  algorithm
    assert(size(bytes,1)==summaryBytes,"Truncated DAF summary record");
    next:=whole(B.real64(bytes,1,file.littleEndian),file.lastSummary);
    previous:=whole(B.real64(bytes,9,file.littleEndian),file.lastSummary);
    count:=whole(B.real64(bytes,17,file.littleEndian),25);
    epochs:=zeros(count,2);
    descriptors:=fill(0,count,6);
    for i in 1:count loop
      p:=25+40*(i-1);
      epochs[i,:]:={B.real64(bytes,p,file.littleEndian),B.real64(bytes,p+8,file.littleEndian)};
      descriptors[i,:]:={signed32(bytes,p+16,file.littleEndian),signed32(bytes,p+20,file.littleEndian),
        B.number(bytes,p+24,4,file.littleEndian),B.number(bytes,p+28,4,file.littleEndian),
        B.number(bytes,p+32,4,file.littleEndian),B.number(bytes,p+36,4,file.littleEndian)};
      assert(epochs[i,1]<=epochs[i,2] and descriptors[i,5]>=1 and
        descriptors[i,5]<=descriptors[i,6] and descriptors[i,6]<=div(file.fileBytes,wordBytes),
        "Invalid SPK segment bounds");
    end for;
  end summaries;

  function type2Directory "Decode the four directory words at the end of a type 2 segment"
    input Integer bytes[:];
    input Boolean littleEndian;
    input Segment segment;
    output Directory value;
  protected
    Integer payload=segment.lastWord-segment.firstWord-3;
  algorithm
    assert(segment.dataType==2 and size(bytes,1)==4*wordBytes and payload>=5,"Expected a type 2 SPK segment");
    value:=Directory(B.real64(bytes,1,littleEndian),B.real64(bytes,9,littleEndian),
      whole(B.real64(bytes,17,littleEndian),payload),whole(B.real64(bytes,25,littleEndian),payload));
    assert(value.interval>0 and value.recordCount>0 and value.wordsPerRecord>=5 and
      mod(value.wordsPerRecord-2,3)==0 and mod(payload,value.wordsPerRecord)==0 and
      div(payload,value.wordsPerRecord)==value.recordCount,"Invalid type 2 SPK directory");
  end type2Directory;

  function recordRange "Locate the only type 2 record needed at this epoch"
    input Segment segment;
    input Directory directory;
    input Real tdb_s;
    output Integer offset "Zero-based file byte offset";
    output Integer length "Octets to read";
  protected
    Real index;
    Integer recordIndex;
  algorithm
    assert(tdb_s>=segment.firstEpoch and tdb_s<=segment.lastEpoch and directory.interval>0 and
      directory.recordCount>0,"Epoch outside the SPK segment");
    index:=(tdb_s-directory.startEpoch)/directory.interval;
    assert(index>=0 and index<=directory.recordCount,"Epoch outside the type 2 directory");
    recordIndex:=min(directory.recordCount-1,integer(index));
    offset:=wordBytes*(segment.firstWord-1+recordIndex*directory.wordsPerRecord);
    length:=wordBytes*directory.wordsPerRecord;
  end recordRange;

  function type2Coefficients "Decode one position record in Cartesian axis and increasing degree order"
    input Integer bytes[:];
    input Boolean littleEndian;
    input Integer wordsPerRecord;
    output Real midpoint,radius;
    output Real coefficients[3,div(wordsPerRecord-2,3)];
  protected
    Integer count=div(wordsPerRecord-2,3);
  algorithm
    assert(count>0 and wordsPerRecord==2+3*count and size(bytes,1)==wordBytes*wordsPerRecord,
      "Truncated or invalid type 2 SPK record");
    midpoint:=B.real64(bytes,1,littleEndian);
    radius:=B.real64(bytes,9,littleEndian);
    assert(radius>0,"Invalid type 2 SPK record radius");
    for axis in 1:3 loop
      for degree in 1:count loop
        coefficients[axis,degree]:=B.real64(bytes,1+wordBytes*(1+(axis-1)*count+degree),littleEndian);
      end for;
    end for;
  end type2Coefficients;

  impure function readIndex "Read the file and summary records, skipping all coefficient data"
    input String path;
    output Header file;
    output Real epochs[:,2] "Start and end TDB epochs";
    output Integer descriptors[:,6] "Target, center, frame, data type and inclusive word addresses";
  protected
    Real pageEpochs[:,2];
    Integer pageDescriptors[:,6];
    Integer current,previous=0,next,back;
  algorithm
    file:=header(B.readRange(path,0,summaryBytes),B.fileSize(path));
    epochs:=zeros(0,2);
    descriptors:=fill(0,0,6);
    current:=file.firstSummary;
    while current<>0 loop
      (next,back,pageEpochs,pageDescriptors):=summaries(
        B.readRange(path,(current-1)*summaryBytes,summaryBytes),file);
      assert(back==previous and (if next==0 then current==file.lastSummary else
        next>current and next<=file.lastSummary),"Invalid DAF summary chain");
      epochs:=cat(1,epochs,pageEpochs);
      descriptors:=cat(1,descriptors,pageDescriptors);
      previous:=current;
      current:=next;
    end while;
  end readIndex;

  function lookup "Find the last matching segment, respecting SPK segment precedence"
    input Real epochs[:,2];
    input Integer descriptors[size(epochs,1),6];
    input Integer target,center;
    input Real tdb_s;
    input Integer frame=1;
    output Segment segment;
  algorithm
    for i in size(epochs,1):-1:1 loop
      if descriptors[i,1]==target and descriptors[i,2]==center and descriptors[i,3]==frame and
        tdb_s>=epochs[i,1] and tdb_s<=epochs[i,2] then
        segment:=Segment(epochs[i,1],epochs[i,2],descriptors[i,1],descriptors[i,2],
          descriptors[i,3],descriptors[i,4],descriptors[i,5],descriptors[i,6]);
        return;
      end if;
    end for;
    assert(false,"No SPK segment covers the requested target, centre, frame and epoch");
    segment:=emptySegment;
  end lookup;

  impure function readType2Directory
    input String path;
    input Header file;
    input Segment segment;
    output Directory directory;
  algorithm
    assert(segment.firstWord>=1 and segment.lastWord<=div(file.fileBytes,wordBytes) and
      segment.lastWord-segment.firstWord>=8,
      "Invalid type 2 SPK segment extent");
    directory:=type2Directory(B.readRange(path,wordBytes*(segment.lastWord-4),4*wordBytes),
      file.littleEndian,segment);
  end readType2Directory;

  impure function readType2
    input String path;
    input Header file;
    input Segment segment;
    input Directory directory;
    input Real tdb_s;
    output Real midpoint,radius;
    output Real coefficients[3,div(directory.wordsPerRecord-2,3)];
  protected
    Integer offset,length;
  algorithm
    (offset,length):=recordRange(segment,directory,tdb_s);
    assert(offset>=0 and length>=0 and offset<=file.fileBytes-length,"Type 2 SPK record exceeds file bounds");
    (midpoint,radius,coefficients):=type2Coefficients(B.readRange(path,offset,length),
      file.littleEndian,directory.wordsPerRecord);
  end readType2;

protected
  function whole "Check a double-encoded unsigned integer before converting it"
    input Real raw;
    input Integer limit;
    output Integer value;
  algorithm
    assert(raw>=0 and raw<=limit and raw==floor(raw),"Invalid DAF integer");
    value:=integer(raw);
  end whole;

  function signed32
    input Integer bytes[:],first;
    input Boolean littleEndian;
    output Integer value;
  protected
    Real raw=B.unsignedValue(bytes,first,4,littleEndian);
  algorithm
    value:=integer(if raw>=2147483648.0 then raw-4294967296.0 else raw);
  end signed32;
end SPK;
