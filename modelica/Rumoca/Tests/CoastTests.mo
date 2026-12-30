within Rumoca.Tests;
model CoastTests "Shore survey, advancing bore, overturning lip and sheltered spray"
  import Rumoca.Rendering.CoastCycle;
  import Rumoca.Rendering.CoastCrest;
  import Rumoca.Rendering.WindSpill;
  CoastCycle.TransectUV survey(x=2,y=11,cx=2,cy=7,columns=8);
  CoastCycle.Transect location(dx=3,dy=4,cx=0,cy=0,startX=0,startY=0,spanX=3,spanY=4);
  CoastCycle.Profile wave(x=location.x,y=location.y,spanX=3,spanY=4,
    originX=0,originY=0,swell=.3,phase=1.5707963267948966,waveX=.06,waveY=.08,
    wind=.4,bearing=.9272952180016122,clock_s=0);
  CoastCrest.BreakSection crest(x=.5,y=.2,seed=.5,drops=0,phase=wave.age,
    strength=wave.strength,facing=wave.facing,scale=wave.sizeM,harbor=1);
  CoastCrest.BreakLaunch lip(px=0,py=0,nx=wave.nx,ny=wave.ny,run=wave.run,
    sizeM=crest.sizeM,ragged=wave.ragged,age=crest.age,lip=crest.lip,strike=crest.strike,
    seedX=0,seedZ=.5,drops=0,clock_s=0,poseX=.5,poseY=1,frame=crest.frame);
  model BeachSpray
    extends CoastCrest.BreakDrop(weight=.8,frame=.5,age=.2,seed=.5,sizeM=.3,clipW=3);
  end BeachSpray;
  BeachSpray openBeach(occluded=0),pier(occluded=1);
  WindSpill.WindDrop wind(seed=.5,clipW=3,weight=.8,occluded=0),
    blocked(seed=.5,clipW=3,weight=.8,occluded=1);
equation
  assert(abs(survey.u-.3125)<1e-8 and abs(location.inland-wave.span)<1e-8,
    "A translated survey ray hits the texel center and reaches still water at one span");
  assert(abs(wave.amplitude-.5)+abs(wave.duration-sqrt(2))+abs(wave.run)<1e-8,
    "At the break the wave has zero travel and uses the combined wind and swell depth");
  assert(crest.visible>.99 and lip.east>0 and lip.north>0 and
    abs(lip.launchX)+abs(lip.launchY)<1e-8,
    "The overturning lip samples its origin while the section advances");
  assert(abs(openBeach.coverage-.8)+abs(wind.coverage-.8)+pier.coverage+blocked.coverage<1e-8,
    "The pier masks both kinds of spray and leaves open-water droplets intact");
end CoastTests;
