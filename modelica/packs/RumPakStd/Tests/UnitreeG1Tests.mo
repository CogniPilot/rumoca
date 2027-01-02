// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package UnitreeG1Tests "Unitree G1 physics checks"
  import G1 = RumPakStd.Entities.UnitreeG1;
  model UnilateralSolve "One active acceleration limit, one inactive row and unused capacity"
    import Newton = Rumoca.MultiBodyLie.UnilateralNewton;
    Real error;
    function check
      input Real warm;
      output Real error;
    protected
      Real a[1], rate[1];
      Integer iterations;
    algorithm
      // 2*a + 3*(a-5) = 0. The second lower bound stays inactive.
      (a,rate,iterations) := Newton.solve([2.0],{0.0},{warm},fill(1.0,3,3,1),
        fill(1,3,1),{1,1,0},zeros(3),
        {3.0,7.0,100.0},{5.0,-1.0,40.0},2,2.0);
      error := abs(a[1]-3)+abs(rate[1]-6)+abs(iterations-1);
    end check;
  equation
    error = check(-1);
    assert(error < 1e-10,
      "The unilateral solve must minimize the active quadratic in one step");
  end UnilateralSolve;

  model ContactStorage "Derive the support bound independently over all allowed pairs"
    import Rig = RumPakStd.Entities.UnitreeG1.Data;
    function largestPath
      input Integer parent[:], body[:], pair[:,2];
      output Integer largest;
    protected
      Integer a, b, width;
    algorithm
      largest := 0;
      for i in 1:size(pair,1) loop
        a := 0;
        b := 0;
        if pair[i,1] > 0 then
          a := body[pair[i,1]];
        end if;
        if pair[i,2] > 0 then
          b := body[pair[i,2]];
        end if;
        width := 0;
        // Body IDs follow topological order. Walk to the least common ancestor.
        for k in 1:size(parent,1) loop
          if a == b then
            break;
          end if;
          width := width+(if max(a,b) == 1 then 6 else 1);
          if a > b then
            a := parent[a];
          else
            b := parent[b];
          end if;
        end for;
        assert(a == b, "No common ancestor in the G1 tree");
        largest := max(largest,width);
      end for;
    end largestPath;
    output Integer columns;
  equation
    columns = largestPath(Rig.parent,Rig.body,Rig.pair);
    assert(columns == Rig.maxContactColumns, "The G1 contact column capacity must be tight");
  end ContactStorage;

  model PyramidIdentities "Check a sparse branch, a hinge limit and both tangents against explicit rows"
    import P = Rumoca.MultiBodyLie.PyramidBlocks;
    function groupedNormals "Two equal supports separated by a mismatch and an inactive contact"
      input Real scale;
      output Real error;
    protected
      Real J[6,3,3], A[5,3], H[3,3];
      Integer column[6,3];
    algorithm
      J := zeros(6,3,3);
      J[:,1,:] := [1,2,0; 2,-3,0; 100,50,0; scale,-1,0; 2,1,0; 0,0,0];
      column := [1,3,0; 1,2,0; 1,3,0; 1,3,0; 2,3,0; 0,0,0];
      A := [1,0,2; 2,-3,0; 100,0,50; scale,0,-1; 0,2,1];
      H := P.hessian(identity(3),J,column,{1,1,1,1,1,0},zeros(6),
        {2,3,4,5,6},{-1,-1,1,-1,-1});
      error := sum(abs(H-identity(3)-transpose(A)*diagonal({2.0,3.0,0.0,5.0,6.0})*A));
    end groupedNormals;

    function check
      input Real coefficient;
      output Real error;
    protected
      Real J[3,3,3], A[5,3], mu[3];
      Integer column[3,3], edges[3];
      Real v[3], y[5], f[5], weights[5], H[3,3], dense[3,3], mask[5];
      Real treeJ[3,9];
      Integer support[9];
    algorithm
      J := zeros(3,3,3);
      J[1,1,1] := -1;
      J[2,:,:] := [0.25,1.5,0;-1,2.5,0;0.5,-1,0];
      column := [2,0,0;1,3,0;0,0,0];
      edges := {1,4,0};
      mu := {0,coefficient,0};
      A := [0,-1,0;
        0.25-coefficient,0,1.5+coefficient*2.5;
        0.25+coefficient,0,1.5-coefficient*2.5;
        0.25+coefficient*0.5,0,1.5-coefficient;
        0.25-coefficient*0.5,0,1.5+coefficient];
      v := {-1,3,4};
      f := {2,-1,3,4,-2};
      weights := {1,2,3,4,5};
      mask := {-1,2,-3,-4,0};
      y := P.project(J,column,edges,mu,v,5);
      H := P.hessian(identity(3),J,column,edges,mu,weights,mask);
      dense := identity(3)+transpose(A)*diagonal({1.0,0.0,3.0,4.0,0.0})*A;
      error := sum(abs(y-A*v))+sum(abs(P.pullback(J,column,edges,mu,f,3)-transpose(A)*f))
        +sum(abs(H-dense));
      // Siblings 3 and 4 share the root and hinge 1. Only the two terminal hinges remain.
      (treeJ,support) := P.contact({0,1,2,2},{3,4},zeros(4,3),identity(3),identity(3),
        {1,0,0},identity(3));
      error := error+abs(support[1]-8)+abs(support[2]-9)+abs(support[3])
        +abs(treeJ[3,1]-1)+abs(treeJ[2,2]-1);
    end check;
    output Real error;
  equation
    error = check(0.75)+groupedNormals(0.75);
    assert(error < 1e-10, "The packed point Jacobian and the explicit pyramid must agree");
  end PyramidIdentities;

  model SlidingSoles "Home pose lowered 2 mm and moving across the floor at 0.1 m/s"
    // MuJoCo 3.17.0 g1_train.mjb, reset keyframe home, 10 Newton iterations.
    // The acceleration used to start the next solve differs from the damped update.
    output Real speedError;
    output Real warmError;
    output Real countError;
    function check
      input Real speed;
      output Real speedError, warmError, countError;
    protected
      Real q[36], v[35], warm[35];
      Integer iterations, contacts, rows, limits;
    algorithm
      q := G1.Data.home;
      q[3] := q[3]-0.002;
      v := zeros(35);
      v[1] := speed;
      (q,v,warm,iterations,contacts,rows,limits) := G1.Constrained.advance(
        q,v,zeros(35),G1.Data.home[8:36],1,zeros(3));
      speedError := max(abs({v[1],v[3],v[5],v[7],v[9],v[12],v[18],v[21]}-
        {0.095505678410755,0.004824201278083642,-0.06701768369069383,-0.037630934208595014,
         0.006775339789547988,-0.0004784373056900578,0.000262059311464096,0.08271019401749279}));
      warmError := max(abs({warm[1],warm[3],warm[5],warm[12],warm[18]}-
        {-1.725273443025813,0.6360528192963221,-11.470732880986892,
         -0.2318832138634092,0.1363423580532301}));
      countError := abs(28-contacts)+abs(112-rows)+abs(limits);
    end check;
  equation
    (speedError,warmError,countError) = check(0.1);
    assert(countError == 0,"Both ends of every sole capsule must generate four rows");
    assert(speedError < 1e-8 and warmError < 1e-6,"Contact response differs from the pinned step");
  end SlidingSoles;

  model DrivenFlight "One control interval in free flight against the 3.17.0 reference"
    // Four mj_step calls on g1_train.mjb with zero initial velocity, no contacts
    // or active constraint rows, and two joint commands held over the interval.
    constant Real referencePosition[36] = {
      0.0001775626511543534,6.488877581807965e-06,1.7812403164122577,0.999999711573411,
      7.489802819766422e-05,-0.00036205077702543823,-0.0006634475224953614,-0.09736602464542136,
      -5.576215706468859e-05,0.00029480938832687054,0.29852818857367835,-0.20027327845571183,
      -6.563574113601965e-06,-0.09908589146395687,-5.777253589500872e-05,0.00028237701614299693,
      0.2999686331870232,-0.20002052681319443,-6.739105290058169e-06,0.0009206333868058995,
      -0.0001477411081398241,-0.0004936417778203785,0.20068867415439096,0.19997992434622144,
      1.5341424930107595e-05,1.2804134516153298,-1.1573441997036826e-06,9.459574715616219e-05,
      5.338011361540229e-06,0.20011558352296543,-0.20004457020176417,4.664769950055159e-05,
      1.2805389023070175,-1.6315338368746642e-05,0.00016197637785359293,1.1986825255153866e-05};
    constant Real referenceVelocity[35] = {
      0.01421072607944607,0.0005500451970362088,-0.1949639061023166,0.009295195866945629,
      -0.044282963305278096,-0.0955390567818447,0.18134499978235924,-0.004083710949966766,
      0.014786866593695203,-0.08800543926336345,-0.01856581318410062,-0.00037973441479850073,
      0.058556639513635614,-0.003874048744382993,0.0149254245497661,-0.0012954167608931603,
      -0.0010351638023221722,-0.0003826009767577915,0.06132660378667498,-0.008639395682364352,
      -0.054334840781593605,0.05873483652443,-0.002171168645499324,0.0010101851285321396,
      0.030067187451503642,-9.956737014788824e-05,0.006939380182428597,0.00034216244206200616,
      0.012325855764948958,-0.0042493524527286745,0.002891621871172063,0.03713144402176263,
      -0.001049456156667578,0.011684357442628714,0.0008340550077195185};
    output Real positionError;
    output Real velocityError;
  protected
    function check
      input Real heightOffset;
      output Real positionError;
      output Real velocityError;
    protected
      Real position[36];
      Real velocity[35];
      Real command[29];
      Integer active;
      Real gap;
    algorithm
      position := G1.Data.home;
      position[3] := position[3]+heightOffset;
      velocity := zeros(35);
      command := G1.Data.home[8:36];
      command[1] := command[1]+0.06;
      command[15] := command[15]-0.05;
      for tick in 1:4 loop
        (position,velocity,active,gap) := G1.Dynamics.advance(position,velocity,command,false);
      end for;
      positionError := max(abs(position-referencePosition));
      velocityError := max(abs(velocity-referenceVelocity));
    end check;
  equation
    (positionError,velocityError) = check(1);
    assert(positionError < 1e-10 and velocityError < 1e-9,"G1 driven flight disagrees with MuJoCo");
  end DrivenFlight;

  model TorsoOffset "A body-local center shift preserves the central inertia and changes the driven step"
    output Real inertiaError;
    output Real velocityChange;
  protected
    function check
      input Real delta[3];
      output Real inertiaError;
      output Real velocityChange;
    protected
      Real original[6,6], shifted[6,6], transform[6,6];
      Real command[29], position[36], nextPosition[36], baseline[35], perturbed[35];
      Integer active;
      Real gap;
    algorithm
      original := G1.Data.inertia[16,:,:];
      shifted := G1.Dynamics.shiftedInertia(original,delta);
      // A twist (omega,v) at the displaced point has velocity v + omega x delta.
      transform := identity(6);
      transform[4:6,1:3] := [0,delta[3],-delta[2]; -delta[3],0,delta[1]; delta[2],-delta[1],0];
      inertiaError := max(abs(shifted-transpose(transform)*original*transform));

      position := G1.Data.home;
      position[3] := position[3]+1;
      command := G1.Data.home[8:36];
      command[15] := command[15]-0.05;
      (nextPosition,baseline,active,gap) := G1.Dynamics.advance(position,zeros(35),command,false);
      (nextPosition,perturbed,active,gap) := G1.Dynamics.advance(position,zeros(35),command,false,
        torsoOffset=delta);
      velocityChange := max(abs(perturbed-baseline));
    end check;
  equation
    (inertiaError,velocityChange) = check({0.012,-0.007,0.005});
    assert(inertiaError < 1e-12,"The shifted torso inertia changes kinetic energy");
    assert(velocityChange > 1e-8,"The torso offset did not reach the articulated dynamics");
  end TorsoOffset;

  model FootFriction "Only the two sliding soles respond to the floor friction override"
    output Real defaultError;
    output Real frictionlessError;
    output Real minimumDrag;
  protected
    function check
      input Real speed;
      output Real defaultError;
      output Real frictionlessError;
      output Real minimumDrag;
    protected
      Real position[30,3], rotation[30,3,3], velocity[30,3];
      Real baseline[30,6], unitLoads[30,6], frictionless[30,6];
      Real gap, unitGap, freeGap;
      Integer loaded, unitLoaded, freeLoaded;
    algorithm
      // Separate the bodies to isolate the floor. Lower the pelvis sphere and
      // all 28 sole capsule endpoints one millimetre into the floor.
      for link in 1:30 loop
        position[link,:] := {1.0*link,0,1};
        rotation[link,:,:] := identity(3);
        velocity[link,:] := {speed,0,0};
      end for;
      position[1,3] := 0.149;
      position[7,3] := 0.034;
      position[13,3] := 0.034;
      (baseline,loaded,gap) := G1.Contacts.wrenches(position,rotation,velocity,zeros(30,3));
      (unitLoads,unitLoaded,unitGap) := G1.Contacts.wrenches(position,rotation,velocity,zeros(30,3),1);
      (frictionless,freeLoaded,freeGap) := G1.Contacts.wrenches(position,rotation,velocity,zeros(30,3),0);
      assert(loaded == 29 and unitLoaded == loaded and freeLoaded == loaded,
        "Expected 28 loaded sole endpoints and one loaded pelvis sphere");
      defaultError := max(abs(unitLoads-baseline))+abs(gap-unitGap);
      frictionlessError := abs(frictionless[7,4])+abs(frictionless[13,4])+max(abs(frictionless[1,:]-baseline[1,:]))
        +max(abs(frictionless[:,6]-baseline[:,6]))+abs(gap-freeGap);
      minimumDrag := min(-baseline[1,4],min(-baseline[7,4],-baseline[13,4]));
    end check;
  equation
    (defaultError,frictionlessError,minimumDrag) = check(1);
    assert(defaultError < 1e-12 and minimumDrag > 1,"Expected unit friction on the sliding links");
    assert(frictionlessError < 1e-12,"Zero foot friction must only remove sole drag");
  end FootFriction;

  model Grounded "The floating pelvis falls under gravity and the two soles carry load"
    extends G1.Plant;
  equation
    assert(time < 0.019 or (contacts > 0 and gap < 0 and gap > -0.02
      and position[3] < G1.Data.home[3] and velocity[3] > -9.81*time),
      "Expected the G1 sole contacts to slow the descent");
    annotation(experiment(StopTime=0.02,Interval=0.005));
  end Grounded;

  model WalkingCollision "G1 alternates support on a raised floor and stops at a world solid"
    extends G1.Walk(stride=1,world(floorHeight=0.37,nObstacles=1,
      obstacles=[0.9,0,0.9,0.05,1,0.6,0]));
    output Real leftLift=system.rendered.linkPose[7,3]-world.floorHeight-G1.Gait.sole;
    output Real rightLift=system.rendered.linkPose[13,3]-world.floorHeight-G1.Gait.sole;
  equation
    when time>=0.2 then
      assert(system.rendered.nLinks==30 and abs(system.rendered.pose.r[3]-0.37)<1e-6,
        "The body origin must follow the elevated floor and publish all links");
      assert(abs(leftLift)<0.001 and rightLift>0.05,"Right foot must clear the floor during left support");
    end when;
    when time>=0.6 then
      assert(abs(rightLift)<0.001 and leftLift>0.05,"Left foot must clear the floor during right support");
    end when;
    when time>=1.2 then
      assert(blocked>0.5 and speed<1e-6 and steps>=2 and abs(distance-(0.85-system.radius))<1e-5,
        "A commanded walk must stop at the wall and count only the actual travel");
      assert(abs(system.rendered.pose.r[1]-distance)<1e-6 and abs(leftLift)+abs(rightLift)<0.001,
        "The blocked G1 must stand on both feet at the final position");
    end when;
    annotation(experiment(StopTime=1.3,Interval=0.02));
  end WalkingCollision;

  model SceneStep "The ECS contact ports and the compact step agree on a translated floor"
    inner Rumoca.Simulation.Robotics.UniformWorld world(g=9.81,floorHeight=1.5);
    model CheckedG1 "Check solver state at the plant boundary"
      extends G1.System;
      output Real forwardSpeed = plant.velocity[1];
    equation
      when sample(G1.Data.stepSize,1) then
        assert(plant.contacts==28 and plant.rows==112 and plant.limits==0,
          "Expected every sole endpoint and all four faces of its friction pyramid");
        assert(abs(plant.warm[1]+1.725273443025813)<1e-6,
          "Carry the Newton solution across substeps");
      end when;
    end CheckedG1;
    CheckedG1 robot(spawn(positionENU={0,0,1.498}),initialVelocity=cat(1,{0.1},zeros(34)),
      footFriction=1,id=13);
    output Real height = robot.rendered.pose.r[3];
    output Real speed = robot.forwardSpeed;
  equation
    when sample(G1.Data.stepSize,1) then
      assert(robot.rendered.nLinks==30 and robot.rendered.id==13,
        "The entity must publish the 30 ordered G1 link transforms");
      assert(abs(speed-0.095505678410755)<1e-8 and abs(height-2.28169912100639)<1e-8,
        "The terrain-translated ECS contacts must reproduce the sliding step");
    end when;
    annotation(experiment(StopTime=0.01,Interval=0.005));
  end SceneStep;
  annotation(Documentation(info="<html>
<p><code>SlidingSoles</code> starts 2 mm below the home pose with a horizontal speed of 0.1
m/s. <code>FootFriction</code> isolates which contact rows respond when the floor friction
changes.</p>
</html>"));
end UnitreeG1Tests;
