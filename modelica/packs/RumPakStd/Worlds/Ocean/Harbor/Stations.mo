within RumPakStd.Worlds.Ocean.Harbor;
model Stations "Harbor observation posts and starting locations in menu order"
  record View
    parameter String caption;
    parameter Real mount[6] "Eye and look point in island ENU metres";
    parameter Boolean tidal=false "Follow the tide at the beach";
    parameter Boolean floating=false "Follow the local wave elevation";
  end View;

  constant View dock(caption="Boat landing",mount={-8,-44,5.3,-20,-35,1.5});
  constant View waterline(caption="Waterline",mount={-35,-53,0,-23,-15,0},floating=true);
  constant View parlor(caption="Keeper’s sitting room",mount={-19.87,-13.96,5.34,-23.43,-11.57,4.83});
  constant View quarters(caption="Keeper’s bedroom",mount={-20.7,-14.41,8.12,-23.25,-12.04,7.55});
  constant View tower(caption="Lighthouse stairs",mount={-26.29,-13.25,5.27,-29.15,-13.22,5.57});
  constant View lantern(caption="Lantern room",mount={-28.36,-12.53,15.78,-29.77,-13.88,15.91});
  constant View cove(caption="Sheltered harbor",mount={-42,-65,31,-19,-36,1.8});
  constant View lighthouse(caption="Lighthouse",mount={-32,-39,8.1,-23,-14,9});
  constant View boardwalk(caption="Island boardwalk",mount={-22,-49,28,-23,-16,5.5});
  constant View surf(caption="Beach surf",mount={36.1,-5.5,1.44,38.7,.35,.22},tidal=true);
  constant View swash(caption="Beach wash",mount={40.2,-6,4.15,36.8,1,.25},tidal=true);
  constant View rocks(caption="Rock pools",mount={-34,-43,2.48,-31,-37,.65},tidal=true);
  constant View island(caption="Island overview",mount={-34,-78,69,0,-1,0});
  constant View reef(caption="Fringing reef",mount={-38.8,-36.5,-2.1,-42.9,-31.8,-1.86});

  record Berth
    parameter String groups[:] "Compatible starting profiles";
    parameter String id,label;
    parameter String site="" "Survey field or approach reference";
    parameter Boolean wreck=false;
  end Berth;

  constant Berth usual(groups={"default"},id="default",label="Usual start");
  constant Berth walk(groups={"walk","ramp"},id="island-walk",label="Island boardwalk",site="walk");
  constant Berth ramp(groups={"ramp"},id="island-ramp",label="Island boardwalk ramp",site="ramp");
  constant Berth hover(groups={"flight"},id="default",label="Harbor hover");
  constant Berth committeePad(groups={"flight"},id="committee-pad",label="Boston Whaler 190 helipad",site="committee");
  constant Berth islandPad(groups={"flight"},id="island-pad",label="Island helipad",site="island");
  constant Berth wreckDive(groups={"diver"},id="default",label="Wreck dive",site="diverStart");
  constant Berth yatush(groups={"diver","sub"},id="yatush",label="Yatush approach",site="yatush",wreck=true);
  constant Berth satil(groups={"diver","sub"},id="satil",label="Satil approach",site="satil",wreck=true);
  constant Berth abyss(groups={"diver","sub"},id="abyss",label="Abyss",site="abyss");
  constant Berth diveReef(groups={"diver"},id="reef",label="Island reef",site="diverReef");
  constant Berth subReef(groups={"sub"},id="reef",label="Island reef",site="subReef");
  constant Berth beach(groups={"diver"},id="beach",label="Island beach",site="beach");
  constant Berth launch(groups={"powered","sailing"},id="launch",label="Harbor launch",site="launch");
  constant Berth jetty(groups={"powered"},id="jetty",label="South beach approach",site="jetty");
  constant Berth offshore(groups={"powered","sailing"},id="offshore",label="Open water",site="offshore");
end Stations;
