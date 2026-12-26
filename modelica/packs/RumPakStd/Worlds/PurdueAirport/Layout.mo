within RumPakStd.Worlds.PurdueAirport;
package Layout "Runway survey and shared airport obstacle footprints"
  constant Real latitude(unit="deg")=40.412875;
  constant Real longitude(unit="deg")=-86.939363;
  constant Real elevation(unit="m")=184.7088 "Local datum, 606 ft MSL";
  constant Real runways[2,5]=[
    -981.98824816,120.86984527,-0.15873532,2011.68000000,45.72000000;
    29.07812385,-520.88296278,0.70644679,1287.78000000,30.48000000] "10/28 and 05/23. ENU east, north, heading, length, width";
  constant Real thresholdDisplacement[2,2]=[
    0.0000,0.0000;
    0.0000,98.4504] "Metres from each surveyed runway end";
  constant Real buildings[33,7]=[
    596.85000,379.58115,4.91162,24.20000,33.11518,4.50000,-0.03491;
    717.85000,376.57068,5.67672,39.32500,29.35209,4.70000,-0.03491;
    751.12500,424.73822,4.56854,17.39375,10.53665,3.00000,-0.03491;
    843.38750,394.63351,7.32596,25.71250,47.41492,6.00000,-0.05236;
    846.41250,352.48691,4.44938,29.49375,14.29974,3.50000,-0.03491;
    796.50000,399.14921,3.77216,15.12500,11.28927,2.50000,-0.05236;
    917.50000,393.12827,5.46370,41.59375,21.07330,4.30000,-0.03491;
    887.25000,366.03403,4.00082,20.41875,8.27880,2.85000,-0.03491;
    944.72500,420.22251,3.66858,17.39375,7.52618,2.50000,-0.03491;
    545.42500,274.21466,4.72791,55.96250,23.33115,6.25000,0.69813;
    497.02500,242.60471,0.42270,15.12500,8.27880,2.50000,0.69813;
    400.22500,266.68848,9.74649,5.29375,6.77356,11.50000,-0.17453;
    400.22500,248.62565,0.76797,12.10000,27.09424,2.65000,-0.17453;
    354.85000,247.12042,0.20098,6.80625,8.27880,2.00000,-0.13963;
    368.46250,161.32199,3.01332,40.83750,19.56806,4.90000,-0.15708;
    397.20000,170.35340,0.61708,18.15000,9.03141,2.50000,-0.15708;
    256.53750,195.94241,2.70097,21.93125,18.81545,5.00000,-0.15708;
    295.86250,186.91099,0.58073,10.58750,15.05236,2.50000,-0.15708;
    304.93750,414.20157,2.58376,35.54375,8.27880,2.40000,-0.17453;
    297.37500,379.58115,2.13840,35.54375,9.03141,2.40000,-0.17453;
    285.27500,341.95026,1.56865,35.54375,11.28927,2.40000,-0.17453;
    280.73750,302.81414,1.12114,36.30000,10.53665,2.40000,-0.17453;
    382.07500,334.42408,1.34766,35.54375,5.26832,2.50000,-0.17453;
    374.51250,305.82461,0.91661,34.78750,5.26832,2.25000,-0.17453;
    377.53750,429.25393,3.68608,22.68750,17.31021,3.30000,-0.17453;
    419.88750,417.21204,4.76262,21.93125,18.81545,4.35000,-0.17453;
    454.67500,412.69634,3.95037,15.12500,15.05236,3.30000,-0.17453;
    501.56250,402.15969,5.81417,18.90625,17.31021,5.00000,-0.17453;
    360.90000,450.32723,2.76441,9.83125,6.77356,2.00000,-0.17453;
    38.73750,361.51832,3.08931,32.51875,49.67277,4.85000,-0.03491;
    -74.70000,257.65707,1.83950,58.23125,21.07330,4.60000,-0.01745;
    -0.58750,226.04712,-0.02713,41.59375,15.05236,2.40000,-0.05236;
    -433.16250,378.07592,4.00175,67.30625,36.87827,6.30000,-0.01745] "Centre, half extents, and yaw, in shared obstacle-box order";
  constant String buildingDescription[33]={
    "Amelia Earhart Terminal|terminal",
    "Historic terminal|hall",
    "Airport Road service building|hall",
    "Aviation Technology|hall",
    "Aviation Technology south wing|hall",
    "Aviation Technology west annex|hall",
    "Aerospace Technology|hangar",
    "Aerospace Technology office|hall",
    "Aerospace Technology east annex|hall",
    "East apron hangar|hangar",
    "East apron hangar office|hall",
    "Lafayette tower|tower",
    "Tower operations building|hall",
    "Tower equipment shed|hall",
    "FBO east hangar|hangar",
    "FBO east office|hall",
    "FBO west hangar|hangar",
    "FBO west office|hall",
    "West apron north row 1|t-hangar",
    "West apron north row 2|t-hangar",
    "West apron north row 3|t-hangar",
    "West apron north row 4|t-hangar",
    "West apron inner row 1|t-hangar",
    "West apron inner row 2|t-hangar",
    "West apron maintenance hangar 1|hangar",
    "West apron maintenance hangar 2|hangar",
    "West apron maintenance hangar 3|hangar",
    "West apron maintenance hangar 4|hangar",
    "West apron service shed|hall",
    "Aviation research support|hall",
    "Aviation maintenance support|hall",
    "Aviation support annex|hall",
    "West airport operations building|hall"};
end Layout;
