model NacaCruiseDesign "Level cruise of a 600 kg trainer"
  parameter Real initialCamber = 0.018;
  parameter Real initialPosition = 0.50;
  parameter Real initialThickness = 0.159;
  parameter Real minimumThickness(min=0.11, max=0.16) = 0.11 "Structural envelope, chord fraction";
  parameter Real momentLimit = 0.08 "Maximum absolute cruise quarter-chord Cm";
  parameter Real liftReserve = 0.05 "Extra approach lift at nine degrees, fraction";
  Real iterationClock(start=0, fixed=true) "Design iterations";
  Real camber, position, thickness, liftToDrag, cruiseCm, approachCl, cruiseAlpha;
  function polar "Trimmed viscous response and reverse-mode gradient of aircraft L/D"
    input Real z[3] "Normalized camber, camber position, thickness";
    output Real ld;
    output Real cm;
    output Real slowCl;
    output Real alpha;
    output Real grad[3];
  protected
  // BEGIN fitted polar
  constant Integer n = 35;
  constant Integer parent[n] = {1, 1, 1, 1, 2, 2, 3, 2, 3, 4, 5, 5, 6, 7, 5, 6, 7, 8, 9, 10, 11, 11, 12, 13, 14, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20};
  constant Integer axis[n] = {1, 3, 2, 1, 3, 2, 2, 1, 1, 1, 3, 2, 2, 2, 1, 1, 1, 1, 1, 1, 3, 2, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1};
  constant Real dragCounts[n] = {62.26673519, 4.606219638, 4.205311147, -3.869145765, 0.007309276275, -1.337446685, 1.007340643, 1.762578827, -3.902836345, 3.99062295, -0.07543816308, -0.1128153154, -0.2063758793, -0.3718445044, -0.571364271, 0.06924704618, -0.6890283597, -1.774344376, -5.224689481, 0.8285180654, 0.0609831865, 0.1437116741, -0.0256276953, 0.1378430184, 0.08446587474, 0.162029532, 0.3315721078, 0.1012155934, 0.901494157, 0.286103121, 1.823647594, -1.507545365, -0.6734900429, -0.5299703536, 0.5289335127};
  constant Real moment[n] = {-0.06836055788, 0.0002987993609, -0.01455882971, -0.04153042089, 0.0007309186895, 0.0003277268375, 0.0001001771265, 0.001354540654, -0.008761291353, 0.002124294368, -2.998255036e-05, -0.000148725943, 0.0003136697102, -0.0005601306264, -0.0002127515819, -0.0001814293001, -4.386301659e-05, 6.642873574e-05, 1.445298813e-05, 0.0003487962639, -0.0001100089485, 4.566686186e-06, -6.758471837e-06, -3.383239419e-05, -8.505824628e-06, 3.580265812e-05, 8.054569274e-06, 2.085737538e-05, -0.0003613808824, -4.711318018e-05, -0.0001666080107, -0.0006218155462, -0.0003044290098, 3.780307684e-05, -0.0008561025611};
  constant Real approachLift[n] = {1.259866528, -0.003142702251, 0.009488543957, 0.1380226599, -0.006969933069, -0.008356826341, 0.002333592027, -0.01297169299, -0.001621363062, -0.007561613276, -2.819713499e-05, -0.0006494821303, 0.001593525682, 0.00125442566, 0.003439103547, -0.01001682646, 0.004165998179, -0.004766000955, -0.004577238566, 0.002832598842, 1.4845308e-05, 0.0004048703431, 0.001102937144, -0.0007875956487, 0.001397177245, 0.001317560024, -0.0008246147399, 0.003180133792, 0.0009815627803, 0.0003464906613, -7.251934386e-05, 0.001237925647, 0.005599476184, -0.001608953245, -0.0009426896602};
  constant Real incidence[n] = {2.718885202, -0.04897964477, -0.2584140964, -1.697272114, 0.02364674813, 0.01465694294, -0.002983495016, 0.02429119252, -0.1810779718, 0.02455885652, -7.475836596e-05, -0.002364910978, 0.01003616209, -0.01523626597, -0.007195064758, 0.005174159509, 0.000925883856, 0.004136601268, -0.009766580024, -0.003659132432, -0.00360295591, 0.0005810737243, 0.0001819317946, -0.0004568977768, -0.007858544103, 0.001763699969, -0.00124950484, 0.0003307146467, -0.01247467005, -0.002283221835, 0.0008065920424, -0.01924363325, -0.009003547462, 0.01375255184, 0.003131289859};
  // END fitted polar
    constant Real cl = 600*9.81/(0.5*1.225*36^2*12);
    constant Real otherDrag = 0.015 + cl^2/(3.14159265358979*(12/1.2^2)*0.82);
    Real node[n], bar[n], cd;
  algorithm
    node := zeros(n);
    node[1] := 1;
    for j in 2:n loop
      node[j] := node[parent[j]] * z[axis[j]];
    end for;
    cd := 0.0001*(dragCounts*node) + otherDrag;
    ld := cl/cd;
    cm := moment*node;
    slowCl := approachLift*node;
    alpha := incidence*node;

    // Seed the scalar L/D output with 1. Propagate its cotangent through
    // the reciprocal, the drag dot product and each multiplication in reverse.
    bar := (-0.0001*cl/cd^2)*dragCounts;
    grad := zeros(3);
    for j in n:-1:2 loop
      grad[axis[j]] := grad[axis[j]] + bar[j]*node[parent[j]];
      bar[parent[j]] := bar[parent[j]] + bar[j]*z[axis[j]];
    end for;
  end polar;

  function search "Feasible projected gradient ascent with backtracking"
    input Integer steps;
    input Real m, p, t, tMin, cmLimit, reserve;
    output Real camber, position, thickness, ld, cm, slowCl, alpha;
  protected
    constant Real requiredSlowCl = 600*9.81/(0.5*1.225*27^2*12);
    Real z[3], next[3], lo[3], grad[3], trialGrad[3];
    Real trialLd, trialCm, trialCl, trialAlpha, stepSize;
    Boolean accepted;
  algorithm
    assert(tMin>=0.11 and tMin<=0.16 and cmLimit>0 and reserve>=0,
      "Use a thickness floor within the fitted range, a positive moment bound and a nonnegative lift reserve");
    z := {(m-0.025)/0.015, (p-0.425)/0.125, (t-0.135)/0.025};
    next := z;
    lo := {-1,-1,max(-1,(tMin-0.135)/0.025)};
    (ld,cm,slowCl,alpha,grad) := polar(z);
    assert(min(z-lo)>=-1e-9 and max(z)<=1+1e-9 and abs(cm)<=cmLimit
      and slowCl>=requiredSlowCl*(1+reserve), "Choose a feasible initial airfoil within the fitted domain");
    for k in 1:24 loop
      if k > steps then
        break;
      end if;
      stepSize := 0.16/max(1e-10,max(abs(grad)));
      accepted := false;
      for backtrack in 1:16 loop
        for d in 1:3 loop
          next[d] := min(1,max(lo[d],z[d]+stepSize*grad[d]));
        end for;
        (trialLd,trialCm,trialCl,trialAlpha,trialGrad) := polar(next);
        if trialLd>ld+1e-9 and abs(trialCm)<=cmLimit and trialCl>=requiredSlowCl*(1+reserve) then
          z := next;
          ld := trialLd;
          cm := trialCm;
          slowCl := trialCl;
          alpha := trialAlpha;
          grad := trialGrad;
          accepted := true;
          break;
        end if;
        stepSize := stepSize*0.5;
      end for;
      if not accepted then
        break;
      end if;
    end for;
    camber := 0.025+0.015*z[1];
    position := 0.425+0.125*z[2];
    thickness := 0.135+0.025*z[3];
  end search;

equation
  der(iterationClock) = 1;
  (camber, position, thickness, liftToDrag, cruiseCm, approachCl, cruiseAlpha) =
    search(integer(iterationClock + 0.00001), initialCamber, initialPosition, initialThickness,
           minimumThickness, momentLimit, liftReserve);
  annotation(experiment(StopTime=24, Interval=1, Solver="rk-like"));
end NacaCruiseDesign;
