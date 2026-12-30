// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
partial model SwimmingCommands "Body-relative commands shared by the swimmer and the controlling session"
  input Real patrol(min=0,max=1)=0;
  input Real turn(min=-1,max=1)=0 "Port positive";
  input Real pitch(min=-1,max=1)=0 "Nose up positive";
  input Real effort(min=-1,max=1)=0;
  input Real bank(min=-1,max=1)=0 "Right side down positive";
  input Real sprint(min=0,max=1)=0;
end SwimmingCommands;
