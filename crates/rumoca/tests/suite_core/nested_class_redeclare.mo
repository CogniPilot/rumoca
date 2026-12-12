package Q
  partial model TwoPin
    Real v;
  end TwoPin;
  model Resistor
    extends TwoPin;
    parameter Real R = 1;
  equation
    v = R * time;
  end Resistor;
  model Doubler
    extends TwoPin;
    parameter Real R = 1;
  equation
    v = 2 * R * time;
  end Doubler;
  model Circuit
    parameter Real k = 1;
    Real y = k * time;
    replaceable model Load = Resistor constrainedby TwoPin;
    Load load;
  end Circuit;
  model Outer
    Circuit c;
  end Outer;
  model Outer2
    Outer b;
  end Outer2;
  model OuterInnerA "the inner declaration redeclares to Doubler"
    Circuit c(redeclare model Load = Doubler(R = 3));
  end OuterInnerA;
  model OuterInnerFinal "the inner redeclaration is final"
    Circuit c(redeclare final model Load = Doubler(R = 3));
  end OuterInnerFinal;
  model Single "the working single level, for reference"
    Circuit c(redeclare model Load = Resistor(R = 5));
  end Single;
  model Nested
    Outer o(c(redeclare model Load = Resistor(R = 5)));
  end Nested;
  model TwoLevels
    Outer2 t(b(c(redeclare model Load = Resistor(R = 5))));
  end TwoLevels;
  model OuterWins "outer Resistor(R = 5) replaces the inner Doubler(R = 3)"
    OuterInnerA w(c(redeclare model Load = Resistor(R = 5)));
  end OuterWins;
  model FinalRefused
    OuterInnerFinal f(c(redeclare model Load = Resistor(R = 5)));
  end FinalRefused;
  model WithValue "a nested value modifier beside the redeclare"
    Outer o(c(k = 7, redeclare model Load = Resistor(R = 5)));
  end WithValue;
  model ComponentOverClassSingle "the component modifier beside the class redeclare, one level"
    Circuit c(redeclare model Load = Resistor(R = 5), load(R = 7));
  end ComponentOverClassSingle;
  model ComponentOverClass "the same one level up"
    Outer o(c(redeclare model Load = Resistor(R = 5), load(R = 7)));
  end ComponentOverClass;
  model UnmarkedSingle
    Circuit c(Load = Doubler);
  end UnmarkedSingle;
  model UnmarkedNested
    Outer u(c(Load = Doubler));
  end UnmarkedNested;
end Q;
