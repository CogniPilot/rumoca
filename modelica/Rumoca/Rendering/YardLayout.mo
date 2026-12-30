// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model YardLayout "House walk and boundary planting on an unobstructed street frontage"
  input Real area,height,rise,corners,run,alignment,room;
  input Real clearance "Nearest wall corner behind the threshold along the path";
  input Real endpoint "Plan distance to the nearest street endpoint";
  output Real eligible,frontage;
  model Path "Walk details after checking the terrain and obstacle envelope"
    input Real halfWidth;
    input Real threshold "Step top above the local ground in metres";
    input Real grade "Absolute rise divided by horizontal run";
    input Real mailSeed,hedgeSeed "Stable bytes from the footprint identifier";
    output Real drawWalk,lift,addStep,addMailbox,addHedge,hedgeCount;
  equation
    drawWalk = noEvent(if threshold >= -0.10 and threshold < 0.55 and grade <= 0.20 then 1 else 0);
    lift = min(0.13,max(0.032,threshold));
    addStep = noEvent(if threshold > 0.25 then 1 else 0);
    addMailbox = noEvent(if halfWidth > 1.55 and mailSeed < 60 then 1 else 0);
    addHedge = noEvent(if halfWidth > 2.3 and hedgeSeed < 145 then 1 else 0);
    hedgeCount = max(1,noEvent(ceil((halfWidth-1.4)/0.76)));
  end Path;
  model Planting "Hedge colour by property and irregular growth per section"
    input Real variation,sampleSeed "Deterministic bytes from the footprint identifier";
    output Real red,green,blue,depth,height,skew;
  protected
    Real tint,noise;
  equation
    tint = variation/255;
    noise = sampleSeed/255;
    red = 0.036 + 0.043*tint;
    green = 0.084 + 0.053*tint;
    blue = 0.024 + 0.009*tint;
    depth = 0.34 + 0.09*noise;
    height = 0.52 + 0.22*noise + 0.16*tint;
    skew = (noise - 0.5)*0.17;
  end Planting;
equation
  eligible = noEvent(if area >= 55 and area < 235 and height < 10.5 and
    height-rise >= 2.5 and corners <= 14 and run >= 2.3 and run < 13
    and room >= 1.15 and alignment >= 0.965
    and clearance >= 0.12 and endpoint >= 2 then 1 else 0);
  frontage = min(4.7,max(0,room-0.38));
end YardLayout;
