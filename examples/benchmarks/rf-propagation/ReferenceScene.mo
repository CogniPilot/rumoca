// SPDX-License-Identifier: Apache-2.0
model ReferenceScene "Sionna RT direct and radar cases with a moving ECS blocker"
  import Rumoca.Simulation.Core;
  import Rumoca.Simulation.Systems;
  parameter Real carriers[3]={1.8e9,3.5e9,28e9};
  output Real response[12,3,2] "Channel at carrier offsets -30, 0, and 30 kHz";
  Core.RenderedPort poses[6];
  Systems.Render render(nEntities=6);
  Systems.RadioPropagation radio(
    nEntities=6,nPaths=12,nTriangles=2,samplePeriod=.1,
    transmitter=fill(1,12),receiver={2,3,1,1,2,3,1,1,2,3,1,1},
    reflector={0,0,4,5,0,0,4,5,0,0,4,5},
    frequency={carriers[div(i-1,4)+1] for i in 1:12},crossSection=fill(3,12),
    triangleEntity={6,6},
    localTriangles={{{0,-5,-5},{0,5,-5},{0,5,5}},{{0,-5,-5},{0,5,5},{0,-5,5}}});
protected
  function linkResponses
    input Boolean valid[12];
    input Real delay[12],doppler[12],gain[12,2];
    output Real response[12,3,2];
  algorithm
    for i in 1:12 loop
      response[i,:,:] := Rumoca.Communications.channelFrequencyResponse(
        {valid[i]},{delay[i]},{doppler[i]},{{gain[i,1],gain[i,2]}},{-30000,0,30000},.00025);
    end for;
  end linkResponses;
equation
  for i in 1:6 loop
    poses[i].id=i;
    poses[i].meshId=0;
    poses[i].nLinks=0;
    poses[i].pose.q={1,0,0,0};
    connect(poses[i],render.entities[i]);
    connect(poses[i],radio.entities[i]);
  end for;
  poses[1].pose.r={0,0,0};
  poses[2].pose.r={32,0,0};
  poses[3].pose.r={32,0,0};
  poses[4].pose.r={48,0,0};
  poses[5].pose.r={48,0,0};
  poses[6].pose.r={16,if time>=.05 and time<.15 then 0 else 20,0};
  // Each sample compares an instantaneous position and velocity with Sionna.
  radio.velocity=[0,0,0;-6,0,0;4,0,0;-6,0,0;4,0,0;0,0,0];
  response=linkResponses(radio.valid,radio.delay,radio.doppler,radio.gain);
  annotation(experiment(StartTime=0,StopTime=.25,Interval=.01));
end ReferenceScene;
