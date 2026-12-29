// SPDX-License-Identifier: Apache-2.0
within RumPakStd;
model MotionSample "Local mechanical and fluid sounds sampled over one second"
  output Real shoe "Heel strike and quieter toe contact";
  output Real sole "Humanoid sole landing and a short drive resonance";
  output Real rotor "Four propellers running at slightly different speeds";
  output Real propeller "Two-bladed model aircraft propeller";
  output Real servo "Position servo motor and gear train";
  output Real turbulence "Turbulent flow over a moving underwater body";
  output Real thruster "Ducted electric thruster and water noise";
protected
  Real phase, hiss, eddies, wash, heel, toe, contact, fade, shaft;
equation
  // Integral cycles keep the motor and water loops continuous at the seam.
  phase=6.283185307179586*time;
  eddies=sin(73*phase+6*sin(23*phase+1.7*sin(47*phase)));
  wash=sin(251*phase+19*eddies+4*sin(151*phase));
  hiss=sin(1331*phase+12*wash+4*sin(1811*phase));
  turbulence=(.77+.13*sin(3*phase)+.1*sin(7*phase))*(.52*eddies+.18*wash+.035*hiss);
  contact=min(1,600*time);
  fade=max(0,min(1,50*(.15-time)));
  heel=contact*exp(-26*time);
  toe=exp(-51*abs(time-.096));
  shoe=fade*(heel*(.6*sin(79*phase+3*contact)+.42*eddies+.28*wash+.13*hiss)
    +toe*(.23*wash+.14*hiss+.19*sin(117*phase)));
  sole=fade*(heel*(.73*sin(105*phase)+.42*wash+.21*hiss)
    +contact*exp(-17*time)*(.26*sin(361*phase)+.1*sin(927*phase)));
  shaft=112*phase+.06*sin(11*phase);
  propeller=.15*sin(shaft)+.49*sin(2*shaft)+.16*sin(4*shaft)+.07*sin(6*shaft)
    +(.12+.07*sin(2*shaft))*wash+.035*hiss;
  rotor=.21*sin(196*phase)+.22*sin(199*phase)+.22*sin(204*phase)+.18*sin(209*phase)
    +.11*sin(402*phase+.6*sin(5*phase))+.08*wash+.04*hiss;
  servo=.21*sin(186*phase)+.36*sin(744*phase+.33*sin(19*phase))
    +.14*sin(1488*phase)+.055*hiss;
  thruster=.27*sin(69*phase)+.18*sin(138*phase)+.14*sin(345*phase)+.45*turbulence;
end MotionSample;
