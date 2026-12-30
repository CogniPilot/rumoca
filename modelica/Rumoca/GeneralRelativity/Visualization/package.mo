within Rumoca.GeneralRelativity;
package Visualization "Embedding surfaces, curvature fields and a newline-delimited JSON scene stream for the Three.js viewer"
  annotation(Documentation(info="<html>
<h4>Scene stream</h4>
<p>Models write one JSON object per line to a text file through
<code>Modelica.Utilities.Streams.print</code>. The <code>...Scene</code> examples put the file in
<code>~/Documents/Visualization</code> by default; see
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.scenePath\">scenePath</a>. The viewer in
<code>examples/general_relativity/threejs/index.html</code> opens that file
in a browser without a server and renders:</p>
<ul>
<li><code>scene</code>: name, chart (<code>spherical</code> or <code>cartesian</code>),
length unit and a reference radius (<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.beginScene\">beginScene</a>);</li>
<li><code>surfaceRow</code>: one radius of an embedding surface with its Kretschmann
colour value (<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeEmbeddingSurface\">writeEmbeddingSurface</a>);</li>
<li><code>profile</code>: <code>g<sub>tt</sub></code>, <code>g<sub>rr</sub></code>, Ricci scalar and
Kretschmann against radius (<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeRadialProfile\">writeRadialProfile</a>);</li>
<li><code>field</code>: a scalar sampled on a plane, for tidal or curvature maps
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeFieldSlice\">writeFieldSlice</a>);</li>
<li><code>sphere</code>: a reference sphere such as a horizon or planet
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeSphere\">writeSphere</a>);</li>
<li><code>slice</code> and <code>sliceField</code>: the equatorial plane of the metric sampled on a grid, with
the lapse, the river speed, frame dragging and light-cone speeds of
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.spacetimePointAt\">spacetimePointAt</a>
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeSpacetimeSlice\">writeSpacetimeSlice</a>);</li>
<li><code>metric</code>: the metric family and parameters, for the ray tracer
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeMetric\">writeMetric</a>);</li>
<li><code>view</code>: the style the viewer opens with and its options
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeView\">writeView</a>);</li>
<li><code>track</code>: a named body with its colour and scalar labels
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeTrack\">writeTrack</a>);</li>
<li><code>sample</code>: one point of a trajectory with scalars attached, optionally tagged
with its track (<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeSample\">writeSample</a>).
The viewer animates every track against coordinate time <code>x[1]/c</code>;</li>
<li><code>lens</code>: a gravitational lens (model, mass, redshifts, shape) for the lensing style
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLens\">writeLens</a>);</li>
<li><code>lensImage</code> and <code>lensFit</code>: the images and the result of a lens inversion for the lensfit style
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLensImage\">writeLensImage</a>,
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLensFit\">writeLensFit</a>; both, with the inversion itself, from
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLensInversion\">writeLensInversion</a>, once per case for a library).</li>
</ul>
<h4>Visualization styles</h4>
<p>The viewer shows the same scene in interchangeable styles: <b>embedding</b> (3D, embedded
equatorial plane), <b>river</b> (space flowing into the hole, Hamilton and Lisle's river model),
<b>river3d</b> (the same flow as a 3D grid of falling shells), <b>clocks</b> (a time-contracting grid of clocks running at the lapse), <b>spacetime</b> (a 2+1 diagram of
worldlines with light cones) <b>raytrace</b> (GPU ray tracing of null geodesics), <b>lensing</b> (a telescope-like image of
galaxies lensed by a foreground galaxy, from <a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLens\">writeLens</a>),
<b>lensfit</b> (observed, simulated and residual images of a lens inversion with its cost and mass history, from
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLensImage\">writeLensImage</a> and
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.writeLensFit\">writeLensFit</a>) and <b>twins</b> (an interactive twin-paradox
Minkowski diagram). The slice-based styles
drop one spatial dimension. The easiest way to provide everything is one
<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.SceneRecorder\">SceneRecorder</a> component per
simulation; <code>examples/general_relativity/threejs/README.md</code> lists the style options.</p>
<h4>Embedding surfaces</h4>
<p>For a static spherically symmetric metric with <code>g<sub>&theta;&theta;</sub> = r&sup2;</code>
the equatorial slice <code>t = const, &theta; = &pi;/2</code> embeds in Euclidean
3-space as a surface of revolution with <code>dz/dr = sqrt(g<sub>rr</sub> - 1)</code>.
For Schwarzschild this is Flamm's paraboloid <code>z = 2 sqrt(r<sub>s</sub>(r - r<sub>s</sub>))</code>
(<a href=\"modelica://Rumoca.GeneralRelativity.Visualization.flammParaboloid\">flammParaboloid</a>).
The surface is coloured by the Kretschmann scalar so curvature is visible
even where the embedding is nearly flat.</p>
<p>The writers are impure and may only be called from initial sections,
when-clauses or other impure functions.</p>
</html>"));
end Visualization;
