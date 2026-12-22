within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
model FishHabitat "Reef guidance and water boundary response for one fish school"
  input Real prior[12,6]=zeros(12,6);
  input Real proposed[12,6]=zeros(12,6);
  input Real active[12]=zeros(12);
  input Real radius[12]=fill(.09,12);
  input Real hits[12,5]=fill(-1,12,5) "Sweep fraction (-1 for no hit), unit normal and penetration";
  input Real blocked[12]=zeros(12) "A second sweep hit an obstacle along the slide";
  input Real orbit[9]=zeros(9) "Time, reef centre east/north, speed, phase, origin east/north and route radii";
  input Real members[12,4]=zeros(12,4) "Along-track, cross-track, depth offset and phase";
  input Real floorHeight[12,2]=zeros(12,2) "Terrain including reef rise, and highest coral plus clearance";
  input Real guide[12,4]=zeros(12,4);
  output Real submerged[12,6] "Proposed state constrained to the water surface";
  output Real slide[12,6] "Start and end of the post-impact sweep";
  output Real resolved[12,6] "State after applying the wall reaction";
  output Real reefPath[12,4] "Local east/north, depth oscillation and heading";
  output Real reefGuide[12,4] "Reef guidance in world axes";
  output Real initialState[12,6] "Initial position and velocity on the migration lane";
protected
  function swimmingLane
    input Real orbit[9],members[12,4];
    output Real path[12,4];
  protected
    Real phase,heading,lane;
  algorithm
    phase:=orbit[1]*orbit[4]+orbit[5];
    heading:=atan2(orbit[9]*cos(phase),-orbit[8]*sin(phase));
    for i in 1:12 loop
      lane:=members[i,2]+.11*sin(1.2*orbit[1]+members[i,4]);
      path[i,:]:={orbit[2]+orbit[8]*cos(phase)+members[i,1]*cos(heading)-lane*sin(heading),
        orbit[3]+orbit[9]*sin(phase)+members[i,1]*sin(heading)+lane*cos(heading),
        members[i,3]+.22*sin(.6*orbit[1]+members[i,4])+.32,heading};
    end for;
  end swimmingLane;

  function worldGuide
    input Real path[12,4],origin[2],floorHeight[12,2];
    output Real target[12,4];
  algorithm
    for i in 1:12 loop
      target[i,:]:={path[i,1]+origin[1],path[i,2]+origin[2],
        max(min(-.65,floorHeight[i,1]+path[i,3]),floorHeight[i,2]),path[i,4]};
    end for;
  end worldGuide;

  function seedSchool
    input Real guide[12,4],active[12];
    output Real state[12,6];
  algorithm
    state:=zeros(12,6);
    for i in 1:12 loop
      if active[i]>.5 then
        state[i,1:3]:=guide[i,1:3];
        state[i,4:5]:=.53*{cos(guide[i,4]),sin(guide[i,4])};
      end if;
    end for;
  end seedSchool;

  function underSurface
    input Real proposed[12,6],active[12],radius[12];
    output Real state[12,6];
  algorithm
    state:=proposed;
    for i in 1:12 loop
      if active[i]>.5 and proposed[i,3]>-radius[i]-.03 then
        state[i,3]:=-radius[i]-.03;
        state[i,6]:=min(0,proposed[i,6]);
      end if;
    end for;
  end underSurface;

  function slidePath
    input Real prior[12,6],state[12,6],hits[12,5];
    output Real sweep[12,6];
  protected
    Real delta[3],normal[3],fraction;
  algorithm
    sweep:=zeros(12,6);
    for i in 1:12 loop
      if hits[i,1]>=0 then
        delta:=state[i,1:3]-prior[i,1:3];
        normal:=hits[i,2:4];
        fraction:=max(0,min(1,hits[i,1])-.001);
        sweep[i,1:3]:=prior[i,1:3]+fraction*delta+(.003+hits[i,5])*normal;
        sweep[i,4:6]:=sweep[i,1:3]+(1-fraction)*(delta-min(0,delta*normal)*normal);
      end if;
    end for;
  end slidePath;

  function wallReaction
    input Real state[12,6],sweep[12,6],hits[12,5],active[12],blocked[12];
    output Real next[12,6];
  protected
    Real normal[3];
  algorithm
    next:=state;
    for i in 1:12 loop
      if active[i]>.5 and hits[i,1]>=0 then
        normal:=hits[i,2:4];
        next[i,1:3]:=if blocked[i]>.5 then sweep[i,1:3] else sweep[i,4:6];
        next[i,4:6]:=state[i,4:6]-min(0,state[i,4:6]*normal)*normal;
      end if;
    end for;
  end wallReaction;
equation
  submerged=underSurface(proposed,active,radius);
  slide=slidePath(prior,submerged,hits);
  resolved=wallReaction(submerged,slide,hits,active,blocked);
  reefPath=swimmingLane(orbit,members);
  reefGuide=worldGuide(reefPath,orbit[6:7],floorHeight);
  initialState=seedSchool(guide,active);
end FishHabitat;
