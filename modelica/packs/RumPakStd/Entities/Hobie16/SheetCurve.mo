within RumPakStd.Entities.Hobie16;
model SheetCurve "Resolve a displayed fall from the solver's paid span and the actual sheave rims"
  input Real nodes[9,3] "Sparse supported path from the sailing system";
  input Real attitude[4] "Hull to world quaternion, scalar first";
  output Real line[33,3] "Equal-arc samples in the gravity plane, in hull coordinates";
protected
  function clearance "Height of the trampoline, crossbars and side rails under a fall"
    import Deck=Rumoca.Marine.Sailing.Trampoline;
    input Real p[3];
    output Real height;
  algorithm
    height:=if p[1]<Deck.eastBounds[3] or p[1]>Deck.eastBounds[6] or abs(p[2])>Deck.northBounds[4] then -10
      else .006+(if p[1]<Deck.eastBounds[4] then Deck.deckHeight[2]
      elseif p[1]>Deck.eastBounds[5] then Deck.deckHeight[3]
      elseif abs(p[2])>Deck.northBounds[5] then Deck.deckHeight[4] else Deck.deckHeight[1]);
  end clearance;

  function supported "Limit free line at first support. Excess paid line stays on deck"
    import curve=Rumoca.Marine.Sailing.hangingLine;
    input Real samples[9,3],q[4];
    output Real points[33,3];
  protected
    Real up[3],a[3],b[3],span[3],delta[3],paid,chord,run2,lower,upper,trial,free[33,3];
    Boolean hit;
  algorithm
    up:={2*(q[2]*q[4]-q[1]*q[3]),2*(q[3]*q[4]+q[1]*q[2]),1-2*(q[2]^2+q[3]^2)};
    up:=up/max(1e-9,sqrt(up*up));
    a:=samples[1,:];
    b:=samples[9,:];
    span:=b-a;
    chord:=sqrt(span*span);
    paid:=0;
    for j in 1:8 loop
      delta:=samples[j+1,:]-samples[j,:];
      paid:=paid+sqrt(delta*delta);
    end for;
    // The solver also stores slack resting on the trampoline. Do not
    // lower that entire coil into a nearly vertical fall between sheaves.
    run2:=max(0,span*span-(span*up)^2);
    lower:=chord;
    upper:=min(paid,sqrt(chord^2+.80^2*run2));
    points:=zeros(33,3);
    free:=zeros(33,3);
    trial:=0;
    hit:=false;
    for j in 1:33 loop
      points[j,:]:=a+((j-1)/32)*span;
    end for;
    // Limit the *length* of a whole catenary. Clamping individual
    // heights at a crossbar can introduce an unsupported vertical kink.
    for step in 1:8 loop
      if upper-lower>.00001 then
        trial:=if step==1 then upper else .5*(upper+lower);
        free:=curve(span,up,trial,33);
        hit:=false;
        for j in 1:33 loop
          free[j,:]:=a+free[j,:];
          hit:=hit or (j>1 and j<33 and free[j,3]<clearance(free[j,:]));
        end for;
        if hit then
          upper:=trial;
        else
          lower:=trial;
          points:=free;
        end if;
      end if;
    end for;
    points[1,:]:=a;
    points[33,:]:=b;
  end supported;
equation
  line=supported(nodes,attitude);
end SheetCurve;
