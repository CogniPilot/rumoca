within Rumoca.Marine.Sailing;
package CruiserGeometry "Survey in the cabin cruiser's forward, port and up frame"
  constant Real stations[12,4]=[-3.74,1.22,.80,-.49;-3.53,1.38,.82,-.56;-2.75,1.55,.87,-.67;
    -1.55,1.615,.92,-.73;-.20,1.61,.96,-.76;1.05,1.55,1.02,-.72;2.10,1.42,1.11,-.61;
    2.85,1.29,1.17,-.55;3.52,1.11,1.22,-.45;4.30,.83,1.27,-.25;4.94,.51,1.31,.02;5.48,.015,1.35,.32]
    "Station, half beam, deck and keel elevations in metres";

  constant Real section[8,2]=[0,1;1,1;.972,.65;.85,.23;0,0;-.85,.23;-.972,.65;-1,1]
    "Closed collision section, signed beam fraction and height fraction";
  annotation(Documentation(info="<html>
<p>The 12 station rows describe a hull in forward, port and up coordinates. Each row
gives longitudinal position, half beam, deck height and keel height in metres. To
reconstruct a cross section, multiply the signed transverse fraction in
<code>section</code> by half beam and interpolate from keel to deck using the height
fraction.</p>
</html>"));
end CruiserGeometry;
