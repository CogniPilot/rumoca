// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package UnitreeG1Tests "Unitree G1 physics checks"
  import G1 = RumPakStd.Entities.UnitreeG1;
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

  model Grounded "The floating pelvis falls under gravity and the two soles carry load"
    extends G1.Plant;
  equation
    assert(time < 0.019 or (contacts > 0 and gap < 0 and gap > -0.02
      and position[3] < G1.Data.home[3] and velocity[3] > -9.81*time),
      "Expected the G1 sole contacts to slow the descent");
    annotation(experiment(StopTime=0.02,Interval=0.005));
  end Grounded;
end UnitreeG1Tests;
