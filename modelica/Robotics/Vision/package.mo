within Robotics;

package Vision "Calibrated visual acquisition, matching and registration"
  annotation(Documentation(info = "<html>
    <p>Visual front-end building blocks:
    <a href=\"modelica://Robotics.Vision.Features\">Features</a> detects and selects
    features; <a href=\"modelica://Robotics.Vision.Matching\">Matching</a> supplies
    descriptors and tracking;
    <a href=\"modelica://Robotics.Vision.Registration\">Registration</a> estimates
    calibrated point alignment; and
    <a href=\"modelica://Robotics.Vision.Sensors\">Sensors</a> supplies camera profiles.
    Use <a href=\"modelica://Robotics.Vision.normalizeImage\">normalizeImage</a> for
    per-channel image preprocessing and
    <a href=\"modelica://Robotics.NeuralNetworks\">NeuralNetworks</a> for inference layers.
    Localization, mapping and visual navigation are in
    <a href=\"modelica://Robotics.SLAM\">SLAM</a>.</p>
    </html>"));
end Vision;
