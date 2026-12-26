model SPKBench
  package SPK = Rumoca.Parsing.SPK;
  constant Integer queries = 20000;

  impure function wallTime
    output Real seconds;
    external "C" seconds=benchmark_wall_time()
      annotation(Include="#include <time.h>\nstatic double benchmark_wall_time(void) { struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t); return t.tv_sec + 1e-9*t.tv_nsec; }");
  end wallTime;

  impure function timeQueries
    input String path;
    input SPK.Header header;
    input SPK.Segment segment;
    input SPK.Directory directory;
    input Boolean cache;
    output Real secondsPerQuery;
    output Real checksum=0;
  protected
    Real started,epoch,midpoint,radius,position[3],velocity[3];
    Real coefficients[3,div(directory.wordsPerRecord-2,3)];
    Integer offset,length,cachedOffset=-1;
  algorithm
    started:=wallTime();
    for i in 1:queries loop
      epoch:=600.0*(i-1)-1000000.0;
      (offset,length):=SPK.recordRange(segment,directory,epoch);
      if not cache or offset<>cachedOffset then
        (midpoint,radius,coefficients):=SPK.readType2(path,header,segment,directory,epoch);
        cachedOffset:=offset;
      end if;
      (position,velocity):=Rumoca.Astronomy.spkType2State(epoch,midpoint,radius,coefficients);
      checksum:=checksum+(sum(position)+sum(velocity));
    end for;
    secondsPerQuery:=(wallTime()-started)/queries;
  end timeQueries;

  function recordLine
    input String label;
    input Real firstEpoch,midpoint,radius;
    input Real coefficients[3,13];
    output String line;
  algorithm
    line:=label+" "+String(firstEpoch,significantDigits=17)+" "+String(midpoint,significantDigits=17)
      +" "+String(radius,significantDigits=17);
    for axis in 1:3 loop
      for k in 1:13 loop
        line:=line+" "+String(coefficients[axis,k],significantDigits=17);
      end for;
    end for;
  end recordLine;

  impure function exportWindow
    input String path;
    input SPK.Header header;
    input SPK.Segment segment;
    input SPK.Directory directory;
  protected
    Real first=-1000000.0;
    Real last=first+600.0*(queries-1);
    Integer firstIndex=integer((first-directory.startEpoch)/directory.interval);
    Integer lastIndex=integer((last-directory.startEpoch)/directory.interval);
    Real coefficients[3,13];
    Real midpoint,radius,started,recordStart;
    Real elapsed=0;
  algorithm
    assert(directory.wordsPerRecord==41,"Unexpected DE440s Moon coefficient count");
    for i in firstIndex:lastIndex loop
      recordStart:=directory.startEpoch+i*directory.interval;
      started:=wallTime();
      (midpoint,radius,coefficients):=SPK.readType2(path,header,segment,directory,recordStart);
      elapsed:=elapsed+(wallTime()-started);
      Modelica.Utilities.Streams.print(recordLine("window",recordStart,midpoint,radius,coefficients));
    end for;
    Modelica.Utilities.Streams.print("preload "+String(elapsed,significantDigits=17));
  end exportWindow;

  impure function run
    input String path;
    output Real secondsPerIndex;
  protected
    SPK.Header header;
    SPK.Segment segment;
    SPK.Directory directory;
    Real epochs[:,2],coefficients[:,:],epoch,midpoint,radius,position[3],velocity[3];
    Integer descriptors[:,6],segmentCount=0;
    Real started,uncached,cached,uncachedChecksum,cachedChecksum;
  algorithm
    (header,epochs,descriptors):=SPK.readIndex(path);
    assert(size(epochs,1)==14,"Unexpected DE440s index");
    segment:=SPK.lookup(epochs,descriptors,301,3,0);
    directory:=SPK.readType2Directory(path,header,segment);
    for i in 1:33 loop
      epoch:=(i-17)*62500000.0;
      (midpoint,radius,coefficients):=SPK.readType2(path,header,segment,directory,epoch);
      (position,velocity):=Rumoca.Astronomy.spkType2State(epoch,midpoint,radius,coefficients);
      Modelica.Utilities.Streams.print("sample "+String(epoch,significantDigits=17)
        +" "+String(position[1],significantDigits=17)+" "+String(position[2],significantDigits=17)
        +" "+String(position[3],significantDigits=17)+" "+String(velocity[1],significantDigits=17)
        +" "+String(velocity[2],significantDigits=17)+" "+String(velocity[3],significantDigits=17));
      Modelica.Utilities.Streams.print(recordLine("native-sample",epoch,midpoint,radius,coefficients));
    end for;
    started:=wallTime();
    for i in 1:256 loop
      (header,epochs,descriptors):=SPK.readIndex(path);
      segmentCount:=segmentCount+size(epochs,1);
    end for;
    secondsPerIndex:=(wallTime()-started)/256;
    assert(segmentCount==256*14,"Unexpected number of indexed segments");
    Modelica.Utilities.Streams.print("index "+String(secondsPerIndex,significantDigits=17));
    for i in 1:5 loop
      (uncached,uncachedChecksum):=timeQueries(path,header,segment,directory,false);
      (cached,cachedChecksum):=timeQueries(path,header,segment,directory,true);
      assert(uncachedChecksum==cachedChecksum,"Caching changed the query results");
      Modelica.Utilities.Streams.print("uncached "+String(uncached,significantDigits=17)
        +" "+String(uncachedChecksum,significantDigits=17));
      Modelica.Utilities.Streams.print("cached "+String(cached,significantDigits=17)
        +" "+String(cachedChecksum,significantDigits=17));
    end for;
    exportWindow(path,header,segment,directory);
  end run;

  parameter Real secondsPerIndex(fixed=false);
initial algorithm
  secondsPerIndex:=run("de440s.bsp");
end SPKBench;
