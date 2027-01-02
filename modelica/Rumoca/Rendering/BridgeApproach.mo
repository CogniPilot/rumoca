// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package BridgeApproach "Pedestrian deck continuation onto a sampled bank"
  model Profile "Land on a stable shoulder within the walking grade envelope"
    input Real top,run,width,left,center,right,ahead;
    output Real accepted,landing,depth;
  protected
    Real high,low;
  equation
    high = max(left,max(center,right));
    low = min(left,min(center,right));
    landing = (left+2*center+right)/4;
    // Steep cuts can pass through deck height well before the bank levels off.
    accepted = noEvent(if run>=6 and high-low<=0.08*width and abs(ahead-center)<=0.6
        and abs(landing-top)<=0.065*run then 1 else 0);
    depth = 0.44;
  end Profile;

  model Bed "Preserve a clear underpass and join the terrain mesh flush at the landing"
    input Real ground,top,grade,run,along;
    input Real reach "Longitudinal extent of one terrain cell";
    output Real elevation;
  protected
    Real finish;
  equation
    finish = top+grade*along-0.025;
    // All vertices of a triangle crossing the joint must lie on the same grade.
    // Elsewhere cut only protrusions, leaving the terrain below the span intact.
    elevation = noEvent(if abs(along-run)<=reach then finish else min(ground,finish));
  end Bed;
  annotation(Documentation(info="<html>
<p><code>Profile</code> estimates a landing height from three bank samples, giving the centre
twice the weight of either edge. Compare the highest and lowest samples when a wide deck fails
to meet a sloping bank cleanly.</p>
</html>"));
end BridgeApproach;
