within RumPakStd.Worlds.Ocean.Harbor;
package SurveyRoute "Local ENU inspection circuits around the two surveyed wrecks"
  import Route = RumPakStd.Entities.Piccard.SurveyRoute;
  constant Integer stations=Route.stations;
  // Clockwise from the south approach. The stern pass overlooks the open cabin.
  constant Real yatush[stations,3]=[-24,21.4,-10.1; -30,21.4,-10.1;
    -34.5,24,-9.5; -34.5,29,-9.5; -26,31,-9.3; -17,31,-9.3;
    -13.5,27,-9.2; -14,21,-9.6];
  // From the southern flank, round the bow, pass the bridge and circle the aft well.
  constant Real satil[stations,3]=[56,-57,-8.5; 74,-57,-8.4;
    81,-53,-8; 81,-46,-7.4; 72,-43,-7.8; 42,-43,-7.8;
    30.5,-46,-8.2; 31,-56,-8.5];

  constant Route.Plan plan(centres=[-24,26;56,-50],first=yatush,second=satil);
end SurveyRoute;
