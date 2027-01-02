within RumPakStd.Astronomy;
record DeepStarMap "NASA Deep Star Maps 2020, including the Milky Way"
  final parameter String resourceUri = "modelica://RumPakStd/Resources/Astronomy/starmap_2020_4k.exr";
  final parameter String referenceFrame = "ICRF";
  final parameter Integer width = 4096;
  final parameter Integer height = 2048;
  annotation(Documentation(info="<html>
<p>The record identifies a 4096 by 2048 sky image in the ICRF frame. Use the URI to locate the
resource in an installed pack. Rendering and image decoding are separate from this
metadata.</p>
</html>"));
end DeepStarMap;
