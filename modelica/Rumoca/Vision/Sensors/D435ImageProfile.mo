within Rumoca.Vision.Sensors;
// Native common D435 stream mode. RGB and depth keep separate optical
// calibrations; this package specifies array extents, not alignment.
// RGB supports60 Hz, depth90 Hz; paired acquisitions use at most60 Hz.
package D435ImageProfile "Image dimensions and default depth scale for the D435"
  constant Integer width = 848;
  constant Integer height = 480;
  constant Integer colorChannels = 3;
  constant Real depthUnits = 0.001 "Default SDK scale, meters per Z16 unit";
  annotation(Documentation(info="<html>
<p>The array extents are 480 rows by 848 columns with three colour channels. A raw depth value
of 1500 corresponds to 1.5 m at the default scale. Equal image extents do not imply aligned
optical coordinates.</p>
</html>"));
end D435ImageProfile;
