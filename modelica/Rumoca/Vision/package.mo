within Rumoca;

package Vision "Calibrated visual acquisition, matching and registration"
  annotation(Documentation(info = "<html>
    <p>Visual front-end building blocks:
    <a href=\"modelica://Rumoca.Vision.Features\">Features</a> detects and selects
    features; <a href=\"modelica://Rumoca.Vision.Matching\">Matching</a> supplies
    descriptors and tracking;
    <a href=\"modelica://Rumoca.Vision.Registration\">Registration</a> estimates
    calibrated point alignment;
    <a href=\"modelica://Rumoca.Vision.AprilTags\">AprilTags</a> finds markers
    and estimates their camera-relative pose; and
    <a href=\"modelica://Rumoca.Vision.Sensors\">Sensors</a> supplies camera profiles.
    Use <a href=\"modelica://Rumoca.Vision.normalizeImage\">normalizeImage</a> for
    per-channel image preprocessing and
    <a href=\"modelica://Rumoca.NeuralNetworks\">NeuralNetworks</a> for inference layers.
    Localization, mapping and visual navigation are in
    <a href=\"modelica://Rumoca.SLAM\">SLAM</a>.</p>
    </html>"));
end Vision;
