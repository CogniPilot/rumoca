within Rumoca.IO;
package JSON "Index JSON object fields and array elements by their UTF-8 byte ranges"
  record Document "JSON token ranges and original octets"
    Integer data[:], first[:],last[:],after[:];
    annotation(Documentation(info="<html>
<p>Keep the original octets with the token index. The inclusive <code>first</code> and
<code>last</code> positions refer to bytes. The <code>after</code> entry is the token
following the whole value, including any nested children.</p>
</html>"));
  end Document;

  function parse "Tokenize a JSON document, retaining UTF-8 strings as byte ranges"
    input Integer data[:];
    output Document doc;
  protected
    Integer n=size(data,1),first[n],last[n],after[n],stack[n],top=0,i=1,t=0,c,start;
    Boolean closed;
  algorithm
    while i<=n loop
      c:=data[i];
      if c==32 or c==10 or c==9 or c==13 or c==44 or c==58 then
        i:=i+1;
      elseif c==93 or c==125 then
        assert(top>0,"Unexpected JSON closing delimiter");
        start:=stack[top];
        assert((c==93 and data[first[start]]==91) or (c==125 and data[first[start]]==123),"Mismatched JSON delimiter");
        after[start]:=t+1;
        last[start]:=i;
        top:=top-1;
        i:=i+1;
      else
        t:=t+1;
        first[t]:=i;
        after[t]:=t+1;
        if c==123 or c==91 then
          top:=top+1;
          stack[top]:=t;
          i:=i+1;
        elseif c==34 then
          closed:=false;
          i:=i+1;
          while i<=n loop
            c:=data[i];
            i:=i+1;
            if c==34 then closed:=true;break;
            elseif c==92 then i:=i+1;
            else assert(c>=32,"Invalid JSON string"); end if;
          end while;
          assert(closed,"Unterminated JSON string");
        else
          assert(c==45 or (48<=c and c<=57) or c==116 or c==102 or c==110,"Invalid JSON value");
          while i<=n loop
            if data[i]<=32 or data[i]==44 or data[i]==93 or data[i]==125 then break; end if;
            i:=i+1;
          end while;
        end if;
        last[t]:=i-1;
      end if;
    end while;
    assert(top==0 and t>=1 and after[1]==t+1,"Incomplete JSON document");
    doc:=Document(data,first[1:t],last[1:t],after[1:t]);
    annotation(Documentation(info="<html>
<p>Supply the UTF-8 bytes of a JSON document. The result retains string spelling and indexes
nested values without converting every number. Use
<a href=\"modelica://Rumoca.IO.JSON.field\">field</a> or
<a href=\"modelica://Rumoca.IO.JSON.item\">item</a> before decoding a scalar. Tokenization
alone does not validate all separators.</p>
</html>"));
  end parse;

  function field "Find a named ASCII object field, returning token zero when absent"
    input Document doc;
    input Integer object;
    input String name;
    output Integer value=0;
  protected
    Integer i=object+1;
  algorithm
    assert(object>0 and doc.data[doc.first[object]]==123,"Expected JSON object");
    while i<doc.after[object] loop
      assert(doc.data[doc.first[i]]==34 and i+1<doc.after[object],"Invalid JSON field");
      if Rumoca.IO.Bytes.ascii(doc.data,doc.first[i]+1,doc.last[i]-doc.first[i]-1)==name then
        value:=i+1;return;
      end if;
      i:=doc.after[i+1];
    end while;
    annotation(Documentation(info="<html>
<p>Given an object token and an ASCII key, return its value token. An absent key gives zero.
Use <a href=\"modelica://Rumoca.IO.JSON.member\">member</a> for a path through several nested
objects.</p>
</html>"));
  end field;
  function item "One-based element of a JSON array"
    input Document doc;
    input Integer arrayToken,index;
    output Integer token=arrayToken+1;
  algorithm
    assert(arrayToken>0 and doc.data[doc.first[arrayToken]]==91 and index>=1,"Expected an array and positive index");
    for i in 2:index loop
      assert(token<doc.after[arrayToken],"Array index out of bounds");
      token:=doc.after[token];
    end for;
    assert(token<doc.after[arrayToken],"Array index out of bounds");
    annotation(Documentation(info="<html>
<p>Pass the token of an array and a one-based element index. The result is another token,
suitable for a typed reader. Check <a href=\"modelica://Rumoca.IO.JSON.count\">count</a>
before indexing an optional array.</p>
</html>"));
  end item;
  function natural "Nonnegative integer metadata with an optional default for absent fields"
    input Document doc;
    input Integer token,fallback=0;
    output Integer value=fallback;
  protected
    Boolean valid;
  algorithm
    if token==0 then return; end if;
    (value,valid):=Text.natural(doc.data,doc.first[token],doc.last[token]);
    assert(valid,"Invalid JSON unsigned integer");
    annotation(Documentation(info="<html>
<p>Read a nonnegative integer such as a dimension. A missing token yields the fallback, which
defaults to zero. Use a distinct fallback when zero is itself a valid dimension.</p>
</html>"));
  end natural;
  function member "Optional object field, traversing nested names separated by dots"
    import S=Modelica.Utilities.Strings;
    input Document doc;
    input Integer object;
    input String path;
    output Integer token=object;
  protected
    Integer i=1,n=S.length(path),dot;
  algorithm
    while token>0 and i<=n loop
      dot:=S.find(path,".",i);
      if dot==0 then dot:=n+1; end if;
      token:=field(doc,token,S.substring(path,i,dot-1));
      i:=dot+1;
    end while;
    annotation(Documentation(info="<html>
<p>Separate nested object keys with dots. For example, <code>camera.width</code> looks under
camera for width. To read a single key containing a literal dot, use
<a href=\"modelica://Rumoca.IO.JSON.field\">field</a>.</p>
</html>"));
  end member;

  function count "Number of array elements, zero for an absent optional array"
    input Document doc;
    input Integer arrayToken;
    output Integer n=0;
  protected
    Integer p=arrayToken+1;
  algorithm
    if arrayToken==0 then return; end if;
    assert(doc.data[doc.first[arrayToken]]==91,"Expected JSON array");
    while p<doc.after[arrayToken] loop
      n:=n+1;
      p:=doc.after[p];
    end while;
    annotation(Documentation(info="<html>
<p>Count immediate array elements. Nested arrays each contribute one element. An absent
optional array gives zero, so retain the original token if absence and an empty array must be
distinguished.</p>
</html>"));
  end count;

  function realValue "Read a decimal, including exponent notation"
    input Document doc;
    input Integer token;
    input Real fallback=0;
    output Real value=fallback;
  protected
    Integer pos;
  algorithm
    if token==0 then return; end if;
    (pos,value):=Text.scanReal(doc.data,doc.first[token]);
    assert(pos==doc.last[token]+1,"Invalid JSON number");
    annotation(Documentation(info="<html>
<p>Decode a decimal or an exponent such as 1.5e2, which gives 150. An absent token gives the
supplied fallback, zero by default.</p>
</html>"));
  end realValue;

  function stringValue "Printable ASCII metadata, preserving the spelling of escapes"
    input Document doc;
    input Integer token;
    input String fallback="";
    output String value=fallback;
  algorithm
    if token==0 then return; end if;
    assert(doc.data[doc.first[token]]==34,"Expected JSON string");
    value:=Bytes.ascii(doc.data,doc.first[token]+1,doc.last[token]-doc.first[token]-1);
    annotation(Documentation(info="<html>
<p>Use for printable ASCII metadata. Escape sequences retain their spelling. An absent token
gives the fallback, an empty string by default. For other text, retain the original byte
range.</p>
</html>"));
  end stringValue;

  function booleanValue "Read a Boolean with a default for a missing field"
    input Document doc;
    input Integer token;
    input Boolean fallback=false;
    output Boolean value=fallback;
  protected
    String word;
  algorithm
    if token==0 then return; end if;
    word:=Bytes.ascii(doc.data,doc.first[token],doc.last[token]-doc.first[token]+1);
    assert(word=="true" or word=="false","Expected JSON Boolean");
    value:=word=="true";
    annotation(Documentation(info="<html>
<p>Read a Boolean token with an optional fallback for token zero. The default fallback is
false. Check the token first if you need to distinguish an absent field from an explicit
false.</p>
</html>"));
  end booleanValue;
  annotation(Documentation(info="<html>
<p>Start with <a href=\"modelica://Rumoca.IO.JSON.parse\">parse</a> to index an octet buffer.
Token 1 is the root of a nonempty document. Look up fields by name or elements by one-based
index, then read a typed value. The tokenizer indexes ranges and does not enforce the full
JSON grammar.</p>
</html>"));
end JSON;
