within RumPakStd.Astronomy;
record DeepStarMap "NASA Deep Star Maps 2020, including the Milky Way"
  final parameter String resourceUri = "modelica://RumPakStd/Resources/Astronomy/starmap_2020_4k.exr";
  final parameter String referenceFrame = "ICRF";
  final parameter Integer width = 4096;
  final parameter Integer height = 2048;
end DeepStarMap;
