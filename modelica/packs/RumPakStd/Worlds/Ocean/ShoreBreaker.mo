within RumPakStd.Worlds.Ocean;
model ShoreBreaker "Control strip of a spilling wave from the first swell through wash"
  input Real phase(min=0, max=1)=0 "Position in the local swell cycle";
  output Integer phaseCount=33 "Texture rows including the two flat poses";
  output Integer stationCount=17 "Points from the offshore edge to the wet sand";
  output Real inland[17](each unit="m") "Displacement toward land";
  output Real height[17](each unit="m") "Elevation above the undisturbed surface";
  output Integer sampleCount=columns "Number of samples along the surface including both endpoints";
  output Real strip[columns,4] "Inland position and height in metres, then the two unit tangent components";

protected
  constant Integer columns=65 "Four equal intervals per pair of control stations";

  function profile "Interpolate the authored poses with horizontal tangents at each key"
    input Real phase;
    output Real x[17];
    output Real z[17];
  protected
    // Each row is one pose. Keep control order through the overturning lip.
    constant Real frames[11]={1,13,21,25,29,33,36,40,45,53,65};
    constant Real along[11,17]=[
      -4,-3.625,-3.25,-2.875,-2.5,-2.125,-1.75,-1.375,-1,-.625,-.25,.125,.5,.875,1.25,1.625,2;
      -4,-3,-2.2,-1.6,-1.1,-.73,-.44,-.22,-.04,.14,.3,.48,.69,.96,1.27,1.63,2;
      -4,-3,-2,-1.3,-.76,-.4,-.18,-.04,.04,.09,.12,.18,.29,.49,.83,1.34,2;
      -4,-3,-2,-1.2,-.58,-.23,.01,.21,.28,.23,.12,.05,.06,.22,.51,1.1,2;
      -4,-3,-2,-1.08,-.51,-.03,.28,.54,.68,.62,.4,.18,.04,.14,.47,1.1,2;
      -4,-3,-2,-1.02,-.36,.18,.57,.85,.96,.88,.65,.37,.12,.14,.39,1.11,2;
      -4,-3,-2,-.97,-.23,.29,.7,.98,1.14,1.05,.74,.46,.22,.15,.4,1.34,2;
      -4,-3,-2,-1,-.37,.14,.55,.88,1.17,1.29,1.24,1.06,.9,1.19,1.58,1.94,2.4;
      -4,-3.1,-2.45,-1.87,-1.37,-.82,-.32,.11,.53,.79,1.05,1.24,1.44,1.73,2.03,2.45,2.9;
      -4,-3.5,-3,-2.45,-1.85,-1.29,-.78,-.23,.28,.8,1.21,1.6,1.93,2.31,2.68,3.09,3.5;
      -4,-3.5,-3,-2.5,-2,-1.5,-1,-.5,0,.5,1,1.5,2,2.5,3,3.5,4];
    constant Real up[11,17]=[
      0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0;
      0,.05,.17,.31,.44,.51,.54,.52,.48,.42,.34,.25,.17,.09,.04,.01,0;
      0,.07,.28,.53,.76,.87,.89,.84,.74,.61,.46,.31,.18,.09,.03,.005,0;
      0,.07,.26,.56,.84,.97,1.01,.97,.89,.84,.79,.64,.4,.17,.05,.006,0;
      0,.07,.24,.56,.82,.995,1.04,.96,.78,.7,.81,.76,.53,.22,.055,.008,0;
      0,.06,.23,.57,.83,.95,.89,.62,.32,.25,.58,.69,.54,.24,.06,.01,0;
      0,.05,.21,.53,.75,.79,.58,.28,.07,.035,.29,.47,.41,.18,.045,.02,0;
      0,.045,.16,.37,.55,.58,.51,.37,.28,.2,.13,.12,.09,.07,.05,.02,0;
      0,.04,.08,.14,.2,.29,.37,.4,.36,.3,.21,.135,.09,.052,.025,.01,0;
      0,.02,.04,.07,.1,.135,.16,.19,.2,.205,.17,.125,.085,.054,.032,.012,0;
      0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0];
    Integer k;
    Real frame,u,w;
  algorithm
    frame := frames[1]+(frames[11]-frames[1])*max(0,min(1,phase));
    k := 1;
    for j in 2:10 loop
      if frame>=frames[j] then k:=j; end if;
    end for;
    u := (frame-frames[k])/(frames[k+1]-frames[k]);
    w := u*u*(3-2*u);
    for j in 1:17 loop
      x[j] := (1-w)*along[k,j]+w*along[k+1,j];
      z[j] := (1-w)*up[k,j]+w*up[k+1,j];
    end for;
  end profile;

  function cubic "Catmull-Rom coordinate between the two central stations"
    input Real a,b,c,d,u;
    output Real p;
  algorithm
    p := b+0.5*u*(c-a+u*(2*a-5*b+4*c-d+u*(3*(b-c)+d-a)));
  end cubic;

  function section "Subdivide each interval and extend the jet where the lip overhangs its return"
    input Real x[17],z[17];
    output Real strip[columns,4];
  protected
    Integer a,b,c,d;
    Real px[columns],pz[columns],s,t,u,overhang,jet,thickness,dx,dz,span;
  algorithm
    overhang := max(0,x[9]-x[13]);
    for i in 1:columns loop
      s := (i-1)/(columns-1);
      t := s*(size(x,1)-1);
      b := 1+integer(t);
      u := t-(b-1);
      a := max(1,b-1);
      c := min(size(x,1),b+1);
      d := min(size(x,1),b+2);
      jet := max(0,1-((s-0.49)/0.235)^2)^2;
      thickness := jet*overhang*sin((0.52-s)*16);
      px[i] := cubic(x[a],x[b],x[c],x[d],u)+0.61*overhang*jet;
      pz[i] := cubic(z[a],z[b],z[c],z[d],u)+0.11*thickness;
    end for;
    // Measure the tangent on the displaced face so lighting follows the curl.
    for i in 1:columns loop
      a := max(1,i-1);
      b := min(columns,i+1);
      dx := px[b]-px[a];
      dz := pz[b]-pz[a];
      span := max(0.0001,sqrt(dx*dx+dz*dz));
      strip[i,1] := px[i];
      strip[i,2] := pz[i];
      strip[i,3] := dx/span;
      strip[i,4] := dz/span;
    end for;
  end section;
equation
  (inland,height) = profile(phase);
  strip = section(inland,height);
end ShoreBreaker;
