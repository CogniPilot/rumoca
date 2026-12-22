# McAllister Park

The local east, north, up frame is centered at 40.44215° N, 86.89060° W and 124.524 m ellipsoidal height. Zero up corresponds to 158.26 m NAVD88. The survey covers 1,350 m on each side, from east −825 to 525 m and north −525 to 825 m.

The Modelica field interpolates two triangles per cell of the 5 m USGS 3DEP grid. Sampling past the edge returns the nearest edge elevation. The Wabash banks and water level are interpolated from 521 cross sections. The water level uses the smoothed DEM centerline, and the modeled channel reaches 3.55 m below that level. The submerged bed and prescribed current are scenario inputs or approximations. The 1 m adaptive terrain refinements and seasonal rendering from Bundle Lab are outside this static export.

The scene includes the Wabash reach, roads, trails, parking areas, mapped buildings and 2,361 lidar-derived canopy placements. The GLB uses metres and glTF axes (east, up, south). Its origin coincides with the Modelica origin. [Download the scene](Visualization/McAllisterPark.glb).

Elevation and canopy data come from USGS. Ground colors use the Indiana statewide leaf-on imagery. [USGS 3DEP](https://elevation.nationalmap.gov/arcgis/rest/services/3DEPElevation/ImageServer) · [Indiana lidar survey](https://usgs-lidar-public.s3.amazonaws.com/IN_Statewide_Opt2_B2_2017/ept.json) · [Indiana imagery](https://registry.opendata.aws/in-imageryleafon/).

The Modelica package, Bundle Lab scene layout and materials, GLB assembly and rendered preview use Apache-2.0. The two Modelica lookup tables and GLB incorporate public-domain USGS elevation and lidar data. The gridded ground colors derive from the Indiana Geographic Information Office's 2025 leaf-on imagery under CC0 1.0. The vertical datum conversion uses NOAA GEOID18. [Library license](../../../../../../../LICENSE) · [Bundle Lab survey source manifest](https://github.com/jgoppert/bundle_web/blob/b27493fc377db86004eccb62b79d3ae9f7ee7303/mcallister-assets.json) · [Indiana imagery license](https://registry.opendata.aws/in-imageryleafon/) · [NOAA GEOID18](https://geodesy.noaa.gov/GEOID/GEOID18/).
