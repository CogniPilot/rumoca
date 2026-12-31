package ParameterFields
  pure function numeric
    input String line;
    input Integer pos;
    input Boolean unsigned=false;
    output Integer following;
    output Real number;
    external "C" ModelicaStrings_scanReal(line,pos,unsigned,following,number);
  end numeric;

  pure function ident
    input String line;
    input Integer pos=1;
    output Integer following;
    output String text;
    external "C" ModelicaStrings_scanIdentifier(line,pos,following,text);
  end ident;

  pure function quoted
    input String line;
    input Integer pos=1;
    output Integer following;
    output String text;
    external "C" ModelicaStrings_scanString(line,pos,following,text);
  end quoted;

  impure function fetch
    input String path;
    input Integer index;
    output String text;
    output Boolean eof;
    external "C" text = ModelicaInternal_readLine(path,index,eof);
  end fetch;

  type Kind = enumeration(Word, Decimal, Quote, Separator);
  record Piece
    Kind tag;
    String spelling;
    Real amount;
  end Piece;

  function take
    input String line;
    input Integer pos=1;
    output Piece part;
    output Integer tail;
  algorithm
    part.spelling := "";
    (tail, part.amount) := numeric(line,pos,false);
    part.tag := Kind.Decimal;
    if pos == tail then
      (tail, part.spelling) := quoted(line, pos);
      part.tag := Kind.Quote;
    end if;
    if pos == tail then
      (tail, part.spelling) := ident(line, pos);
      part.tag := Kind.Word;
    end if;
    if pos == tail then
      part.tag := Kind.Separator;
    end if;
  end take;

  function readCoefficient
    input String path;
    input String key;
    output Real result;
  protected
    Integer row=1,pos,next;
    String text;
    Piece part;
    String traceMessage;
    Boolean done=false,eof;
  algorithm
    (text, eof) := fetch(path, row);
    while not done and not eof loop
      (part, pos) := take(text);
      if (part.tag == Kind.Word or part.tag == Kind.Quote) and key == part.spelling then
        traceMessage := "row " + String(row);
        (part, next) := take(text, pos);
        assert(part.tag == Kind.Decimal, traceMessage);
        result := part.amount;
        assert(next > pos,"number expected");
        done := true;
      else
        row := row + 1;
        (text, eof) := fetch(path, row);
      end if;
    end while;
    assert(done,"unknown field");
  end readCoefficient;

  model Data
    parameter String path="modelica://ParameterFields/Resources/values.txt";
    parameter Real a=readCoefficient(path,"scale");
    parameter Real b=readCoefficient(path,"bias_ref");
    Real y=a*time+b;
  end Data;
end ParameterFields;
