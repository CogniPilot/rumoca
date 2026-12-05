within Rumoca.Vision;
package AprilTags "AprilTag image detection and calibrated pose estimation"
  annotation(Documentation(info="<html><p>Detect standard tag36h11 markers in grayscale camera images.
  The detector finds connected black borders and samples their projective interiors.
  Use these functions with exposed, undistorted images and a visible white quiet zone.
  Pixel coordinates are one-based, x increases right and y increases down.
  Detection accepts one largest decoded marker per call.</p></html>"));
end AprilTags;
