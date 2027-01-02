// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Examples "Native Modelica rendering of ECS entity data"
  import Core = Rumoca.Simulation.Core;

  model ArticulatedFigure "Color-coded links of a MultiBodyLie revolute tree"
    extends Core.Entity(id=1,meshId=1,rendered(maxLinks=7));
    input Real phase;
  protected
    Real p[7,3];
    Real R[7,3,3];
  equation
    (p,R)=Rumoca.MultiBodyLie.Math.revoluteTreePose(
      {0,1,1,3,1,5,1},
      {{0,0,0.40},{0,-0.23,-0.09},{0,0,-0.37},{0,0.23,-0.09},{0,0,-0.37},{0,0,-0.54}},
      {identity(3) for i in 1:6},{{0,0,1},{1,0,0},{1,0,0},{1,0,0},{1,0,0},{0,1,0}},
      {0,0.62*sin(phase),0.23*sin(phase),-0.62*sin(phase),-0.23*sin(phase),0},
      {0,0,0.76},identity(3));
    rendered.pose.r=p[1,:];
    rendered.pose.q={1,0,0,0};
    rendered.nLinks=7;
    for i in 1:7 loop
      rendered.linkPose[i,:]=cat(1,p[i,:],Rumoca.LieGroups.SO3.Quat.from_DCM(R[i,:,:]));
    end for;
    annotation(Documentation(info="<html>
<p>A scalar phase drives the joint angles. Seven rows publish the link poses, each with three
position components followed by a scalar-first quaternion. The renderer associates a separate
radius and colour with each row.</p>
</html>"));
  end ArticulatedFigure;

  model Ground "Static plane entity"
    extends Core.Entity(id=2,meshId=2,rendered(maxLinks=7));
  equation
    rendered.pose.r={0,0,0};
    rendered.pose.q={1,0,0,0};
    rendered.nLinks=0;
    rendered.linkPose=zeros(7,7);
    annotation(Documentation(info="<html>
<p>This plane contributes its root elevation to the scene. It publishes zero active links even
though the common pose buffer reserves space for seven.</p>
</html>"));
  end Ground;

  partial model Display "Scene facts read from the Core Render system"
    extends Software.Camera;
    Rumoca.Simulation.Systems.Render render(nEntities=2,maxLinks=7);
    ArticulatedFigure figure;
    Ground ground;
  protected
    constant Real radii[7]={0.24,0.17,0.14,0.14,0.14,0.14,0.15};
    constant Real colors[7,3]={{0.93,0.55,0.13},{0.96,0.84,0.41},{0.08,0.69,0.77},
      {0.08,0.69,0.77},{0.22,0.42,0.90},{0.22,0.42,0.90},{0.85,0.24,0.19}};
    Real phase(start=0.35,fixed=true);
    Real radius[7];
  equation
    der(phase)=2;
    figure.phase=phase;
    connect(figure.rendered,render.entities[1]);
    connect(ground.rendered,render.entities[2]);
    for i in 1:7 loop
      radius[i]=if i <= render.nLinks[1] and render.meshId[1] == 1 then radii[i] else 0;
    end for;
    annotation(Documentation(info="<html>
<p>This partial scene wires a figure and ground plane to separate render slots. The figure
phase starts at 0.35 and increases by 2 per second. Extend the scene with an image calculation
as in <a href=\"modelica://Rumoca.Rendering.Examples.Frame\">Frame</a>.</p>
</html>"));
  end Display;

  model Frame "CPU reference frame with all pixels in Modelica"
    extends Display;
    output Real rgb[height,width,3];
  equation
    rgb=Software.image(width,height,{0,0,1,3,1,5,0},ray,up,eye,
      render.linkPose[1,:,:],radius,colors,render.pose[2,3]);
    annotation(experiment(StopTime=0.25,Interval=0.25),
      Documentation(info="<html>
<p>Read <code>rgb</code> in row, column and colour-channel order. The scene uses the seven
link poses from the first entity and ground height from the second. The default 0.25 s
experiment advances the figure phase by 0.5.</p>
</html>"));
  end Frame;

  model PathFrame "Optional offline path tracing of the Render system's articulated spheres"
    extends Display(width=12,height=8);
    parameter Integer raysPerPixel(min=1)=8 annotation(Evaluate=true);
    parameter Integer maxBounces(min=0)=3 annotation(Evaluate=true);
    output Real rgb[height,width,3] "Linear RGB";
  protected
    function average
      input Real center[3];
      input Real direction[3];
      input Real vertical[3];
      input Real sizeX, sizeY;
      input Real spheres[:,3];
      input Real radii[size(spheres,1)];
      input Real albedo[size(spheres,1),3];
      input Integer count, bounces;
      input Integer pixel;
      output Real color[3];
    protected
      Real origin[3];
      Integer index;
      Real variates[bounces,2];
    algorithm
      color := zeros(3);
      for sample in 1:count loop
        index := pixel*count+sample;
        origin := center+{0,sizeX*(mod(index*0.754877666,1)-0.5),0}
          +sizeY*(mod(index*0.569840291,1)-0.5)*vertical;
        for bounce in 1:bounces loop
          variates[bounce,1] := mod((index+bounce*count)*0.618033989,1);
          variates[bounce,2] := mod((index+bounce*count)*0.414213562,1);
        end for;
        color := color+PathTracing.diffusePath(origin,direction,spheres,radii,albedo,
          {0.74,0.82,0.89},variates);
      end for;
      color := color/count;
    end average;
  equation
    for row in 1:height loop
      for col in 1:width loop
        rgb[row,col,:] = average(
          eye+{0,(col-(width+1)/2)*1.9/width,0}+up*((height+1)/2-row)*1.55/height,
          ray/sqrt(ray*ray),up,1.9/width,1.55/height,render.linkPose[1,:,1:3],
          radius,colors,raysPerPixel,maxBounces,(row-1)*width+col);
      end for;
    end for;
    annotation(experiment(StopTime=0.25,Interval=0.25),
      Documentation(info="<html>
<p>The default image is 8 rows by 12 columns with three linear colour channels. Each pixel
averages eight rays with up to three bounces. Increasing the sample count changes the
deterministic sample sequence as well as the amount of work.</p>
</html>"));
  end PathFrame;

  model OccludingPanel "One Modelica image of a straight opaque edge moving across a bright panel"
    parameter Integer width(min=1)=12, height(min=1)=8;
    parameter Real angle=0.52 "Angle of the projected normal";
    parameter Real start=-2 "Initial edge offset in pixel units";
    parameter Real speed=4 "Projected edge translation per second";
    output Real rgb[height,width,3] "Box-filtered camera image";
    output Real dRgbOffset[height,width,3] "Image derivative for the panel translation";
  protected
    constant Real behind[3]={0.93,0.59,0.23};
    constant Real inFront[3]={0.12,0.19,0.33};
    VisibilityEdge edges[height*width](each normalX=cos(angle),each normalY=sin(angle),
      each low=inFront,each high=behind);
  equation
    for row in 1:height loop
      for col in 1:width loop
        edges[(row-1)*width+col].offset=start+speed*time
          -cos(angle)*(col-(width+1)/2)-sin(angle)*((height+1)/2-row);
        rgb[row,col,:]=edges[(row-1)*width+col].rgb;
        dRgbOffset[row,col,:]=edges[(row-1)*width+col].dRgbOffset;
      end for;
    end for;
    annotation(experiment(StopTime=1,Interval=0.02),
      Documentation(info="<html>
<p>The default image has 8 rows, 12 columns and three colour channels. Compare
<code>rgb</code> with <code>dRgbOffset</code> near the moving edge. The derivative is with
respect to offset in pixels. Multiply by the speed in pixels per second for the time
derivative where it exists.</p>
</html>"));
  end OccludingPanel;

  model MeshOccluder "Moving triangle edge sampled with and without a nearer occluder"
    MeshEdgeSample view(nTriangles=3);
    MeshEdgeSample hidden(nTriangles=3);
  protected
    Real offset;
    constant Real colors[3,3]={{0.82,0.10,0.02},{0.02,0.20,0.92},{0.19,0.80,0.11}};
    constant Real back[3,3]={{-4,-3,3},{4,-3,3},{0,7,3}};
    constant Real cover[3,3]={{-4,-3,1},{4,-3,1},{0,7,1}};
  equation
    offset = 0.4*time-0.2;
    view.pixel = {0,0};
    hidden.pixel = view.pixel;
    view.background = zeros(3);
    hidden.background = view.background;
    view.colors = colors;
    hidden.colors = colors;
    view.vertices[1,:,:] = {{offset,2,2},{offset,-2,2},{-3,0,2}};
    view.vertices[2,:,:] = back;
    view.vertices[3,:,:] = cover + [10,0,0;10,0,0;10,0,0];
    hidden.vertices[1,:,:] = view.vertices[1,:,:];
    hidden.vertices[2,:,:] = back;
    hidden.vertices[3,:,:] = cover;
    annotation(experiment(StopTime=1,Interval=0.025),
      Documentation(info="<html>
<p>The same vertical edge moves across the centre pixel in two scenes. In one, a nearer
triangle covers the edge. In the other, that triangle is shifted sideways. Compare the colour
responses as the edge passes the centre at 0.5 s.</p>
</html>"));
  end MeshOccluder;

  model CornerCrossing "Oblique edge spanning a pixel corner with both endpoints outside"
    MeshEdgeSample view;
  protected
    Real shift;
  equation
    shift = 0.05*time - 0.025;
    view.vertices[1,:,:] = {{0.6+shift,0.2+shift,2},{0.2+shift,0.6+shift,2},{-3,-3,2}};
    view.colors = [1,0.4,0.2];
    view.background = {0,0,0};
    view.pixel = {0,0};
    annotation(experiment(StopTime=1,Interval=0.025),
      Documentation(info="<html>
<p>Follow the diagonal edge across a pixel centred at the origin. Its two endpoints remain
outside the pixel, yet part of the segment lies inside. This tests coverage that an
endpoint-only check would miss.</p>
</html>"));
  end CornerCrossing;

  model PartialOcclusion "Moving silhouette cut by a nearer triangle"
    parameter Real offset = 0 "Horizontal translation of the rear triangle";
    LayeredTrianglePixel view;
    output Real red "Linear red channel of the partially occluded pixel";
  protected
    Real edgeX;
  equation
    edgeX = offset+0.4*time-0.2;
    view.front = {{-2,0.1},{0,3},{2,0.1}};
    view.rear = {{edgeX,2},{edgeX,-2},{-3,0}};
    view.frontColor = {0.19,0.8,0.11};
    view.rearColor = {0.82,0.1,0.02};
    view.background = {0.02,0.2,0.92};
    view.pixel = {0,0};
    red = view.rgb[1];
    annotation(experiment(StopTime=1,Interval=0.025),
      Documentation(info="<html>
<p>The nearer triangle hides part of the rear silhouette. Follow the red channel as the rear
edge moves from −0.2 to 0.2 at the default offset. Changing offset translates only that
edge.</p>
</html>"));
  end PartialOcclusion;

  model CrossingDepth "Two covering surfaces exchange depth order along a moving diagonal"
    parameter Real offset = 0 "Proximity difference at the middle of the run";
    LayeredTrianglePixel view(frontProximity={offset+time-0.5,1,1});
  equation
    view.front = {{-2,-2},{2,-2},{0,4}};
    view.rear = {{0,4},{2,-2},{-2,-2}};
    view.frontColor = {1,0,0};
    view.rearColor = {0,1,0};
    view.background = {0,0,1};
    view.pixel = {0,0};
    annotation(experiment(StopTime=1,Interval=0.025),
      Documentation(info="<html>
<p>Two triangles cover the same pixel footprint. Their relative depth changes along a diagonal
while the projected vertices stay fixed. Inspect the red and green channels to isolate changes
in depth order.</p>
</html>"));
  end CrossingDepth;

  model Pixel "Sphere and plane proof for one GPU invocation"
    input Real width(min=1)=64;
    input Real height(min=1)=48;
    input Real row=24;
    input Real col=32;
    input Real linkPose[7,7]=zeros(7,7) "One entity's active link-pose rows from Render";
    input Real radius[7]=zeros(7);
    input Real color[7,3]=zeros(7,3);
    input Real planeHeight=0 "Ground entity elevation from Render.pose";
    output Real rgb[3] "Linear color written by this invocation";
  protected
    constant Real ray[3]={-0.96,0,-0.28};
    constant Real up[3]={-0.28,0,0.96};
    constant Real eye[3]={2.88,0,1.45};
    constant Real light[3]={0.36,-0.48,0.8};
    Real origin[3];
    Real floorDepth;
    Real floorPoint[3];
    Real floorLight;
    Real offset[7,3];
    Real projected[7];
    Real discriminant[7];
    Real depth[7];
    Real irradiance[7];
    Real nearest[8];
    Real colorAt[8,3];
  equation
    origin=eye+{0,(col-(width+1)/2)*1.9/width,0}+up*((height+1)/2-row)*1.55/height;
    floorDepth=(planeHeight-origin[3])/ray[3];
    floorPoint=origin+floorDepth*ray;
    floorLight=0.78+0.16*cos(7*floorPoint[1])*cos(7*floorPoint[2]);
    nearest[1]=noEvent(if floorDepth>0 then floorDepth else 1e12);
    colorAt[1,:]=noEvent(if floorDepth>0 then floorLight*{0.43,0.51,0.50} else {0.14,0.26,0.40});
    for i in 1:7 loop
      offset[i,:]=origin-linkPose[i,1:3];
      projected[i]=offset[i,:]*ray;
      discriminant[i]=projected[i]^2-offset[i,:]*offset[i,:]+radius[i]^2;
      depth[i]=-projected[i]-sqrt(noEvent(max(0,discriminant[i])));
      irradiance[i]=0.23+0.77*noEvent(max(0,(offset[i,:]+depth[i]*ray)*light/max(radius[i],1e-6)));
      nearest[i+1]=noEvent(if radius[i]>0 and discriminant[i]>0 and depth[i]>0 and depth[i]<nearest[i]
        then depth[i] else nearest[i]);
      colorAt[i+1,:]=noEvent(if nearest[i+1]<nearest[i] then irradiance[i]*color[i,:] else colorAt[i,:]);
    end for;
    rgb=colorAt[8,:];
    annotation(Documentation(info="<html>
<p>Supply one row and column together with seven pose rows, radii and RGB triples. The three
returned channels describe a single sample. The caller is responsible for assembling samples
into an image.</p>
</html>"));
  end Pixel;
  annotation(Documentation(info="<html>
<p>For a small image with a known derivative, start with
<a href=\"modelica://Rumoca.Rendering.Examples.OccludingPanel\">OccludingPanel</a>. Compare
<a href=\"modelica://Rumoca.Rendering.Examples.Frame\">Frame</a> and
<a href=\"modelica://Rumoca.Rendering.Examples.PathFrame\">PathFrame</a> for two ways to
evaluate the articulated scene. The outputs are numeric arrays.</p>
</html>"));
end Examples;
