within Rumoca.IO;
package Text "Read lines and tokens at one-based positions in an octet buffer"
  function lineRange "Locate a numbered line, excluding its line feed"
    input Integer bytes[:];
    input Integer lineNumber(min=1);
    output Integer first=1;
    output Integer length=0;
    output Boolean endOfFile=true;
  protected
    Integer line=1;
  algorithm
    assert(lineNumber>=1,"Line numbers start at one");
    for i in 1:size(bytes,1) loop
      if bytes[i]==10 then
        if line==lineNumber then
          length:=i-first;
          endOfFile:=false;
          return;
        end if;
        line:=line+1;
        first:=i+1;
      end if;
    end for;
    if line==lineNumber and first<=size(bytes,1) then
      length:=size(bytes,1)-first+1;
      endOfFile:=false;
    end if;
    annotation(Documentation(info="<html>
<p>Line numbers start at one. A line feed ends the line and is excluded from its length. For
{65,10,10}, line 2 starts at byte 3 and has length zero. Check the end-of-file flag to
distinguish this empty line from a missing one.</p>
</html>"));
  end lineRange;

  function skipWhiteSpace "Skip ASCII space and the five whitespace control characters"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Integer endIndex(min=0)=size(bytes,1) "Last octet in the scan";
    output Integer nextIndex;
  algorithm
    assert(startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1),"Invalid text position");
    nextIndex:=TextTokens.skipWhiteSpace(bytes,startIndex,endIndex);
    annotation(Documentation(info="<html>
<p>Scan the inclusive range for the first byte other than ASCII space or whitespace codes 9
through 13. Use the returned index for the next token. If all remaining bytes are whitespace
the result points just past the range.</p>
</html>"));
  end skipWhiteSpace;

  function scanIdentifier "Locate a simple identifier starting with an ASCII letter"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Integer first=startIndex;
    output Integer length=0;
  algorithm
    assert(startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1),"Invalid text position");
    (nextIndex,first,length):=TextTokens.scanIdentifier(bytes,startIndex,endIndex);
    annotation(Documentation(info="<html>
<p>After leading whitespace the first character must be an ASCII letter. The result identifies
the token in the original buffer. For {32,65,49}, the identifier A1 begins at 2, has length 2
and ends just before position 4.</p>
</html>"));
  end scanIdentifier;

  function scanString "Locate the contents of a nonempty quoted string, preserving escapes"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Integer first=startIndex;
    output Integer length=0;
  algorithm
    assert(startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1),"Invalid text position");
    (nextIndex,first,length):=TextTokens.scanString(bytes,startIndex,endIndex);
    annotation(Documentation(info="<html>
<p>The result identifies the contents between quotes without unescaping them. Restrict
endIndex to the current line to prevent a quote on the following line from closing this token.
A failed scan leaves the starting position unchanged.</p>
</html>"));
  end scanString;

  function natural "Decode a nonempty range of decimal digits within the Integer range"
    input Integer bytes[:];
    input Integer first,last;
    output Integer value;
    output Boolean valid;
  algorithm
    (value,valid):=TextTokens.natural(bytes,first,last,Modelica.Constants.Integer_inf);
    annotation(Documentation(info="<html>
<p>Pass the inclusive endpoints of a nonempty digit sequence. For {48,52,50} over positions 1
through 3 the result is 42 with a true validity flag. The flag distinguishes a valid zero from
failure.</p>
</html>"));
  end natural;

  function scanInteger "Read a signed decimal integer unless it begins a real token"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Boolean unsigned=false;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex;
    output Integer number;
  algorithm
    assert(startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1),"Invalid text position");
    (nextIndex,number):=TextTokens.scanInteger(bytes,startIndex,unsigned,endIndex,Modelica.Constants.Integer_inf);
    annotation(Documentation(info="<html>
<p>An immediate decimal point or exponent marker prevents consuming just the integer prefix.
With unsigned set to true even a leading plus sign is rejected. Compare the next index with
the original start to detect failure.</p>
</html>"));
  end scanInteger;

  function scanReal "Read a finite decimal Real with an optional point and exponent"
    input Integer bytes[:];
    input Integer startIndex(min=1)=1;
    input Boolean unsigned=false;
    input Integer endIndex(min=0)=size(bytes,1);
    output Integer nextIndex=startIndex;
    output Real number=0.0;
  algorithm
    assert(startIndex>=1 and startIndex-1<=endIndex and endIndex<=size(bytes,1),"Invalid text position");
    (nextIndex,number):=TextTokens.scanReal(bytes,startIndex,unsigned,endIndex);
    annotation(Documentation(info="<html>
<p>Scan a decimal and optional exponent within the inclusive end index. The result rounds to
binary64. Overflow leaves the index unchanged, while a sufficiently small valid number can
round to zero and advance it.</p>
</html>"));
  end scanReal;

  annotation(Documentation(info="<html><p>The scanners leave <code>nextIndex</code> at <code>startIndex</code> on failure, even after leading whitespace. A successful scan advances to the first byte past the token. All indices and lengths count octets, starting at one for the first byte. The string and identifier results refer to slices of the original buffer, including both bytes of an escaped quote.</p>
  <p><code>scanReal</code> rounds finite decimal input to the nearest binary64 value with ties to even. Overflow fails the scan. Very small magnitudes may round to zero.</p></html>"));
end Text;
