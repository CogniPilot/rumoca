// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model FMI3Tests "Event iteration and communication intervals shared by FMI hosts"
  import ME = Rumoca.Simulation.FMI3.ModelExchange;
  import CS = Rumoca.Simulation.FMI3.CoSimulation;
  function check
    input Real t;
    output Boolean valid;
  protected
    Boolean again, values, nominals, last, advances, accepted, remember;
    Real h, endpoint, nextTime, proposal;
  algorithm
    (again,values,nominals) := ME.eventIteration(false,false,true,false,true,false);
    valid := ME.iterationLimit() > 0 and again and values and not nominals;
    (again,values,nominals) := ME.eventIteration(values,nominals,true,true,false,true);
    valid := valid and not again and values and nominals;
    valid := valid and CS.communicationPoint(t,t,1) and not CS.communicationPoint(t,t,0)
      and not CS.communicationPoint(t,t+0.01,1) and CS.canRetry(true,false)
      and not CS.canRetry(true,true) and not CS.canRetry(false,false);
    (h,endpoint,last,advances) := CS.substep(t,t+1,2);
    valid := valid and last and advances and h == 1 and endpoint == t+1
      and CS.stageTime(t,h,endpoint,0.5,false,last) == t+0.5
      and CS.stageTime(t,h,endpoint,1,true,last) == endpoint;
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,false,0,-0.2,0.9,0.25,4);
    valid := valid and accepted and nextTime == endpoint and proposal == 4 and not remember;
    (h,endpoint,last,advances) := CS.substep(t,t+1,0.5);
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,true,0,-0.2,0.9,0.25,4);
    valid := valid and advances and not last and not accepted and nextTime == t
      and proposal == 0.125 and not remember;
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,false,2,-0.2,0.9,0.25,4);
    valid := valid and not accepted and nextTime == t and proposal < h and not remember;
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,false,1,-0.2,0.9,0.25,4);
    valid := valid and accepted and nextTime == endpoint and remember;
    (h,endpoint,last,advances) := CS.substep(1,2,1e-20);
    valid := valid and not advances;
  end check;
  Boolean policiesValid = check(1.0);
equation
  assert(policiesValid, "Model Exchange updates and Co-Simulation commit and retry rules");
end FMI3Tests;
