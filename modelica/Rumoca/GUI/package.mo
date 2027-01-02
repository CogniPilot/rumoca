within Rumoca;
package GUI "Shared host actions for simulation viewers"
  record PanelKey "One physical bezel key with a context-specific control and legend"
    parameter Integer slot(min=1) "Key index around its screen, clockwise from upper left";
    parameter String page "Screen where the key is active";
    parameter String caption "Visible display legend";
    parameter String action "Control event sent on activation";
    parameter String key "Equivalent keyboard code";
    parameter String alternate="" "Optional controller button";
    parameter String label "Accessible name and purpose";
    parameter String gesture="press" "press or hold";
    annotation(Documentation(info="<html>
<p>The slot counts clockwise from one at the upper left. The active page determines the
caption and action for that slot. Set the accessible label independently of the short caption.
The default gesture is a press.</p>
</html>"));
  end PanelKey;

  record Annunciator "Framed message when a readout exceeds its threshold"
    parameter String signal;
    parameter Real threshold=0;
    parameter String caption;
    parameter Integer x "Horizontal centre in logical pixels";
    parameter Integer y "Vertical centre in logical pixels";
    parameter Integer width(min=1);
    parameter Integer height(min=1);
    parameter Integer textSize(min=1);
    annotation(Documentation(info="<html>
<p>Choose a signal and a threshold in that signal’s units. Position the message by its
horizontal and vertical centre in logical pixels. The default threshold is zero.</p>
</html>"));
  end Annunciator;

  record Visor "Head-relative flight readouts away from the fixed instrument glass"
    parameter Integer color(min=0,max=16777215);
    parameter Integer textSize(min=8) "Font size in logical pixels";
    parameter Integer width(min=1) "Maximum width in logical pixels";
    parameter Integer fadeStart(min=0) "Off-axis head angle where the readouts start to appear, degrees";
    parameter Integer fadeEnd(min=1) "Off-axis head angle for full opacity, degrees";
    parameter String speed "Speed signal in metres per second";
    parameter String altitude "Height signal in metres above sea level";
  end Visor;

  record RadioPreset "Initial music station for a world"
    parameter String stationWorld "Qualified world model";
    parameter String genre "Genre from the installed audio library";
  end RadioPreset;

  record TeamRadio "Channel carrying pilot calls within the selected team"
    parameter Integer receiver(min=1);
    parameter Integer channel(min=1);
    parameter String label;
    parameter String hint;
    parameter String tune;
  end TeamRadio;

  record AirTraffic "Aircraft on a moving chart and in the pilot's view"
    parameter Integer capacity(min=1) "Number of aircraft slots including the viewer";
    parameter Integer trailCapacity(min=0)=0 "Maximum short motion markers on the chart";
    parameter Integer trailLength(min=1)=24 "Marker length in logical pixels";
    parameter Integer teamTrailColor(min=0,max=16777215)=16777215;
    parameter Integer opposingTrailColor(min=0,max=16777215)=16754176;
    parameter Integer aircraftSize(min=1) "Wingspan on a 512 pixel chart";
    parameter Integer teamColor(min=0,max=16777215) "Other aircraft on the same team, sRGB";
    parameter Integer opposingColor(min=0,max=16777215) "Other team, sRGB";
    parameter Integer contactColor(min=0,max=16777215)=16777215 "Unselected contact in the visor, sRGB";
    parameter Integer trackColor(min=0,max=16777215) "Selected contact before lock, sRGB";
    parameter Integer lockColor(min=0,max=16777215) "Selected contact after lock, sRGB";
    parameter Integer markerSize(min=1) "Width of the helmet marker in logical pixels";
    parameter Integer rangeSize(min=1) "Height of range text in logical pixels";
    parameter String rangeUnit="km" "Distance unit for helmet markers";
  end AirTraffic;

  record ChartTracks "One moving symbol per visible body, with a label from its roster entry"
    parameter String labelSignal "Roster field containing the display name";
    parameter String groupSignal "Roster field selecting the chart group";
    parameter Integer silhouette[:,2](each min=0,each max=100)
      "North-facing polygon vertices in percent of the symbol box, from the top left";
    parameter Integer symbolSize(min=1) "Marker size in logical pixels";
    parameter Integer labelWidth(min=1) "Space reserved for each name in logical pixels";
    parameter Integer labelHeight(min=1) "Height of a name in logical pixels";
  end ChartTracks;

  record ChartGroup "Shared legend color for map tracks, roster and nameplates"
    parameter Integer chartGroup(min=1);
    parameter String color "Six hexadecimal sRGB digits";
  end ChartGroup;

  record ChartPoint "A live ENU point and optional connecting line on the navigation chart"
    parameter Integer tool(min=0)=0 "Command index for this point, zero for a fixed symbol";
    parameter String toolLabel="" "Button to select a point for editing";
    parameter String pointKey "Identifier within the instrument panel";
    parameter String visibleWhen="" "Optional readout which must be positive to draw this symbol";
    parameter String eastSignal "Scalar east position in metres";
    parameter String northSignal "Scalar north position in metres";
    parameter String label="" "Short label beside this point";
    parameter Integer labelOffsetX=0 "Horizontal label offset in logical pixels, with a leader to the true point";
    parameter Integer labelOffsetY=0 "Vertical label offset in logical pixels, positive down";
    parameter String fromPoint="" "Point key or subject for a connecting line";
    parameter Integer color(min=0,max=16777215)=16777215 "sRGB";
    parameter String showWith="" "Limit to a scenario offering this command";
  end ChartPoint;

  record ChartCommand "Place one selected point at a chart position"
    parameter String chartRequest "Counter incremented for each placement";
    parameter String chartTarget "One-based tool index";
    parameter String chartEast "Requested easting in metres";
    parameter String chartNorth "Requested northing in metres";
    parameter String chartStatus="" "Optional indicator to show alongside the map";
    parameter String chartHint="" "Prompt while an edit is armed";
  end ChartCommand;

  record DisplacementWake "Inputs for a sampled near-field elevation over a moving hull"
    parameter String sourceField "Array of fourteen six-component line sources from BowWavePatch";
    parameter String headingField "Hull heading from east towards north in radians";
    parameter String forwardField "Forward velocity in metres per second";
    parameter String lateralField "Transverse velocity in metres per second";
    parameter Boolean singleBow=false "Combine both halves of a monohull at one stem";
  end DisplacementWake;

  function inspectionArrow "Compress long vectors while retaining the physical reading"
    input Real origin[3],value[3],reference;
    output Real endpoints[2,3];
    output Real magnitude;
  algorithm
    magnitude:=sqrt(value*value);
    endpoints[1,:]:=origin;
    endpoints[2,:]:=origin+.55*log(1+magnitude/reference)*value/max(1e-8,magnitude);
  end inspectionArrow;

  record Paths "Body-local samples for lines, deformable surfaces, fittings and inspection"
    parameter String pointArray "Body-local positions in metres, forward left up";
    parameter Integer first(min=1)=1 "Index of the first strip, point or segment in the stream";
    parameter String layout="strips" "strips [strips,knots,3], grid [strips*knots,3] or segments [strips,6] from two endpoints. Vertices use [knots,3], frames use [strips,2,3] for a point and its outward normal, vectors use [strips,knots,3] with the arrowhead on the last segment";
    parameter String surface="" "glTF mesh receiving this vertex stream in exported vertex order";
    parameter String anchorGate="" "Scalar readout controlling a group of attached nodes, positive to show";
    parameter String anchors="" "Ordered glTF node names placed at these knots, separated by commas. Frames align the local +Z axis with each normal";
    parameter String layer="" "Optional physics layer, hidden during normal operation";
    parameter String caption="" "Description in the physics inspector";
    parameter String names="" "Optional comma-separated part labels, in strip order";
    parameter String readings="" "Optional scalar array indexed like the strips, in display units";
    parameter String displayUnit="" "Unit appended to each inspection reading";
    parameter Integer strips(min=1)=1;
    parameter Integer knots(min=2)=2;
    parameter Real radius(min=0,unit="m")=.005 "Cord radius or half width of a ribbon";
    parameter Integer color(min=0,max=16777215)=16777215 "Odd strips, sRGB";
    parameter Integer alternate(min=0,max=16777215)=16777215 "Even strips, sRGB";
    parameter Boolean ribbon=false;
    parameter String replaces="" "Names of static preview nodes to hide when paths are bound, separated by commas";
  end Paths;

  record Instances "One range of render slots backed by the same catalog mesh"
    parameter String renderPath "Instance path to this Render system in the composed scenario";
    parameter String modelKey "Qualified catalog identifier, such as Entities.Buoy";
    parameter String asset "glTF resource relative to the catalog model";
    parameter Integer first(min=1)=1;
    parameter Integer count(min=1)=1;
    parameter String showWith="" "Optional command input identifying scenarios that supply this group";
  end Instances;

  record Action "A host command, independent of the input device and renderer"
    parameter String id "Stable action identifier";
    parameter String label;
    parameter String key="" "Optional keyboard code";
    parameter String activeLabel="" "Label when a toggle is active";
  end Action;

  record CommandLimit "Reject one switch transition using the last completed sample"
    parameter String commandId;
    parameter String watchOutput;
    parameter Real maximum;
    parameter String rejectionOutput="" "Readout carrying a new warning for each rejected edge";
    parameter Boolean switchingOn=true;
  end CommandLimit;

  record Page "Navigation for a set of model commands and their live readings"
    parameter String bankName "Connect controls and gauges with the same bank";
    parameter String section="controls" "Owning group in the shared interface";
    parameter String heading "Task name";
    parameter String detail="" "Short description of what can be changed";
  end Page;

  record ManualAxis "Take over a group of actuators from their current automatic positions"
    parameter String axisCommand "Lever or slider input";
    parameter String manualInput "Toggle enabling manual control of this group";
    parameter String positionReadout "Actual position in the control's display units";
    parameter String maximumKey="" "Optional shortcut to move directly to the high stop";
  end ManualAxis;

  record Control "A host input bound to one scalar scenario command"
    extends Action;
    parameter String gesture="toggle" "toggle, axis, ramp, lever, select, hold, count or trim";
    parameter String bank="" "Controls sharing a heading on the instrument panel";
    parameter Boolean positiveLeft=false "Place the positive endpoint on the left for port-positive axes";
    parameter String lowLabel="" "Meaning of the lower bound";
    parameter String highLabel="" "Meaning of the upper bound";
    parameter String negativeKey="" "Key for decreasing or negative motion";
    parameter String alternate="" "Second binding for the positive key";
    parameter String negativeAlternate="";
    parameter String latch="" "Optional toggle that holds this command";
    parameter String latchLabel="" "Name of the separate latching control";
    parameter String padLatch="" "Additional gamepad latch binding";
    parameter String requiresInput="" "Reset when this input is off";
    parameter String inhibitedBy="" "Reset when this input is on";
    parameter String confirmedBy="" "Positive readout when a requested mode has engaged";
    parameter String displayUnit="1" "deg for angular input in radians";
    parameter Real gain=1 "Axis magnitude, ramp rate or trim increment";
    parameter Boolean shiftBoost=true "Apply the standard Shift multiplier to digital travel";
    parameter Real keyGain(min=0,max=1)=1 "Digital travel as a fraction of full stick. Shift accelerates reduced travel";
    parameter Real limit=1 "Upper magnitude for cumulative controls";
    parameter Real neutral=0 "Rest or initial value in display units";
    parameter Boolean optional=false "Hide when this scenario omits the command input";
    parameter String initialReadout="" "Named scenario readout to seed a switch, latch or ramp";
    parameter Boolean parked=false "Active for a parked start";
  end Control;

  record Selector "Detented command, stepped by keyboard and selectable by name"
    extends Control(final gesture="select");
    parameter String options[:] "One label for each zero-based input value";
    parameter Boolean showInTelemetry=false "Include this selector and its current option in detailed telemetry";
  end Selector;

  record Transmitter "Mode-specific two-stick layout, in left X/Y then right X/Y order"
    parameter String selector "Control that selects this layout";
    parameter Integer detent "Zero-based selector position";
    parameter String axes[4] "Command ids, one per axis";
    parameter String positive[4] "Keyboard shortcuts for positive commands";
    parameter String negative[4] "Keyboard shortcuts for negative commands";
    parameter String labels[2] "Left and right stick legends";
  end Transmitter;

  record Readout "A scalar on a committed frame"
    parameter String bank="" "Group this value with the named controls instead of showing it in the status line";
    parameter String outputName;
    parameter String label;
    parameter String displayUnit="";
    parameter Real factor=1;
    parameter Integer precision=0;
    parameter Boolean hideWhenZero=false "Hide a numeric readout while it is zero";
    parameter Boolean annunciator=false "Show just the label while the observation is positive";
    parameter Real respawnDelay(unit="s")=0 "For an event timestamp, reset after this delay. Negative timestamps mean no event";
  end Readout;

  record OptionalReadout "A channel offered only in some environments"
    extends Readout;
    parameter Real fallback=0 "Used only when the scenario does not publish this channel";
    parameter String showWith="" "Only show in a panel when this optional input is connected";
    parameter Boolean summary=false "Repeat this panel reading on the live status line while the panel is closed or open";
    parameter Boolean timer=false "Show a duration in minutes and seconds";
  end OptionalReadout;

  record Indicator "Named states of an optional observation, indexed from zero"
    extends OptionalReadout;
    parameter String states[:];
  end Indicator;

  record Tachometer "Read shaft speed from an unwrapped angle in radians"
    extends Readout(final displayUnit="RPM");
    parameter Integer link(min=1) "One-based rendered link";
    parameter Integer repeats(min=1)=1 "Identical features per revolution";
  end Tachometer;

  record Widget "A typed control, group or live instrument in a host interface"
    extends Action;
    parameter String section="" "Parent, empty at the root";
    parameter String role "Presentation and interaction kind";
    parameter Integer row(min=1);
    parameter String href="" "Destination relative to the simulation site";
    parameter String iconPath="" "Tab stroke in a 24 by 24 view box";
    parameter String gamepadHint="" "Button name in the shortcut guide";
    parameter String requiresService="" "Only offer controls the selected scenario can supply";
    parameter String choiceSource="" "Optional host list for selectors whose options depend on the session";
    parameter String initialValue="" "Initial selection or toggle value. An empty toggle follows its owner across preference restores";
    parameter String mirrors="" "Another toggle controlling the same state";
    parameter String drawerKey="" "Action for this keyboard shortcut while a drawer is open";
    parameter Boolean dismissDrawer=false "Return focus to the scene after this action";
    parameter Boolean revealHeader=false "Restore the header when this readout is enabled";
    parameter Boolean rememberToggle=false "Save this switch across sessions";
    parameter Integer sliderMaximum(min=0)=0 "Positive for a continuous selector accepting whole steps from zero";
    parameter String swapWith="" "Share this selector's choices and swap conflicting selections. The referenced selector wins on restore";
    parameter String enabledBy="" "Selector whose current choice controls whether this selector is enabled";
    parameter String unavailableValue="" "Selection to present when the requested choice lacks a required service";
    parameter String notify="" "Service receiving changes and resets of this preference";
    parameter Boolean sharedPreference=false "Share the preference across display surfaces";
    parameter Boolean launchPreference=false "Allow a launch setting to override the saved value for this session";
    parameter String shortcut="" "Short label when pinned to the toolbar";
    parameter Boolean pinned=false "Pin by default";
  end Widget;

  record InspectionToggle "Reveal a measured path when the user selects one of its parts"
    extends Widget(final role="toggle", final section="diagnostics");
    parameter String pathLayer="" "Stream key when different from the required service";
    parameter String sampleMode="" "Wave choice to activate if hull samples are hidden";
  end InspectionToggle;

  record Choice "Value delivered to the host when a menu item is selected"
    parameter String owner "Widget identifier";
    parameter String requiresLayer="" "Offer the choice when the selected system supplies this layer or service";
    parameter Boolean enablesDependents=true "Enable selectors controlled by this choice";
    parameter String value;
    parameter String label;
  end Choice;

  record WaveChoice "Inspection fields overlaid on the same committed surface"
    extends Choice(owner="waveLayer");
    parameter Boolean samples=false "Include the hull stations when present";
    parameter Boolean wind=false;
    parameter Boolean swell=false;
    parameter Boolean near=false "Show displacement and source strengths";
    parameter Boolean contours=false "Show signed displacement contours";
  end WaveChoice;

  record WaveInk "Wave grid or signed marker, in sRGB with alpha"
    parameter String label;
    parameter String rgba;
  end WaveInk;

  record WaveLegend "Local hull displacement, separate from residual foam"
    parameter String heading="Local hull wake";
    parameter String unitLabel="cm";
    parameter WaveInk surface(label="Surface",rgba="80eaffad");
    parameter WaveInk wind(label="Wind",rgba="58c6f7ae");
    parameter WaveInk swell(label="Swell",rgba="bc97ffb0");
    parameter WaveInk near(label="Local",rgba="ffcb63a0");
    parameter WaveInk trough(label="Trough",rgba="80cdffff");
    parameter WaveInk crest(label="Crest",rgba="ffc582ff");
    parameter WaveInk sink(label="Sinks",rgba="ff9cceff");
    parameter WaveInk source(label="Sources",rgba="fff3cfff");
  end WaveLegend;

  record FormField "An ordered input in an optional host form. Numeric bindings use display units times scale plus offset."
    parameter String control;
    parameter String label;
    parameter Integer row(min=1);
    parameter String kind="number" "number, select, file, datetime-local, group, button or status";
    parameter String parent="";
    parameter String binding="";
    parameter String unitLabel="";
    parameter String initialValue="";
    parameter String hint="";
    parameter Real minimum=0.0;
    parameter Real maximum=0.0 "Zero means no upper bound";
    parameter Real stepSize=0.1;
    parameter Real scale=1.0;
    parameter Real offset=0.0;
  end FormField;

  record SkyChoice "Clock and preview behavior for a Rumoca.Weather.Illumination preset"
    extends Choice(final owner="sky");
    parameter Integer preset(min=0,max=5);
    parameter String wire "Name used by Ocean room peers";
    parameter Boolean animated=false "Refresh on changes in simulation time";
    parameter Boolean needsObserver=false "Requires ephemeris directions";
    parameter Boolean stars=true "Load the stellar catalog";
  end SkyChoice;

  record GraphicsChoice "Draw budgets shared by the scene and the ocean controls"
    extends Choice(final owner="quality");
    parameter Integer target "Desktop physics headroom";
    parameter Integer pixels "Maximum pixels in the scene buffer";
    parameter Real ratio;
    parameter Real capture;
    parameter Integer mesh;
    parameter Integer sky;
    parameter Integer foam;
    parameter Integer detail;
    parameter Integer shadow "Shadow map resolution, zero disables sun shadows";
    parameter Integer shafts;
    parameter Real previewLimit=1.5;
    parameter Real previewScale=1.0;
    parameter Real flightLimit=1.1;
    parameter Real touchLimit=1.1;
    parameter Real traceScale=1.0;
    parameter Integer clouds=1;
    parameter Integer surfaceSamples=1;
    parameter Boolean multisample=true;
    parameter Boolean vertexSlope=false;
    parameter Boolean compactReflection=false;
    parameter Boolean compactOnMobile=false;
    parameter Boolean skipCaptures=false;
    parameter String description;
  end GraphicsChoice;

  record WaterEffects "Water pass switches on the open ocean"
    parameter String reflections="Scene reflections";
    parameter String refraction="Water refraction";
    parameter String shadows="Sun shadows";
    parameter String spray="Boat and surf spray";
    parameter String breakers="Breaking crests";
    parameter String shafts="Underwater sunbeams";
    parameter String hint="Effects save per preset. Resolution and reflections adapt to frame time.";
  end WaterEffects;

  record WeatherProfile "Layer fractions, precipitation rates in mm/h and visibility in metres"
    extends Choice(final owner="conditions");
    parameter Real low=0.0;
    parameter Real middle=0.0;
    parameter Real high=0.0;
    parameter Real rain=0.0;
    parameter Real hail=0.0;
    parameter Real snow=0.0;
    parameter Real visibility=24000.0;
  end WeatherProfile;

  record ForecastForm "Host clock and weather file controls with optional, scheduled overrides"
    parameter String worldTime="World local time";
    parameter String invalidDelay="Enter a nonnegative delay.";
    parameter String scheduled="Override scheduled at {time} s.";
    parameter String cleared="Weather overrides cleared.";
    parameter String invalidClock="Enter a valid date and time in the selected zone.";
    parameter String clockStatus="Simulation UTC set to {utc}";
    parameter String manualStatus="Manual weather";
    parameter String loading="Loading GFS weather…";
    parameter String liveStatus="{source} · valid {utc}";
    parameter String fileStatus="{source} · pinned · valid {utc}";
    parameter String unavailable="Live weather unavailable. {reason}";
    parameter String holding="Holding the last forecast.";
    parameter String chooseFile="Choose a pinned weather file.";
    parameter Integer delayPrecision=2;
    parameter FormField source(control="source",label="Weather source",row=1,kind="select",initialValue="manual");
    parameter Choice manual(owner="source",value="manual",label="Manual");
    parameter Choice pinnedFile(owner="source",value="pinned",label="Pinned file");
    parameter Choice live(owner="source",value="live",label="Live GFS forecast");
    parameter FormField file(control="file",label="Weather file",row=2,kind="file",hint=".json,application/json");
    parameter FormField epoch(control="epoch",label="Simulation date and time",row=3,kind="datetime-local");
    parameter FormField zone(control="zone",label="Time zone",row=4,kind="select",initialValue="utc");
    parameter Choice utc(owner="zone",value="utc",label="UTC");
    parameter Choice localTime(owner="zone",value="local",label="Device local time");
    parameter FormField clock(control="clock",label="Set date and time",row=5,kind="button");
    parameter FormField pin(control="pin",label="Save pinned weather",row=5,kind="button");
    parameter FormField status(control="status",label="Weather status",row=6,kind="status");
    parameter FormField edits(control="edits",label="Weather overrides",row=7,kind="group");
    parameter FormField wind(control="wind",label="Wind speed",row=1,parent="edits",unitLabel="kn",binding="speed",scale=0.5144444444444445);
    parameter FormField direction(control="direction",label="Wind from",row=2,parent="edits",unitLabel="° true",binding="direction",maximum=360.0,stepSize=1.0);
    parameter FormField rain(control="rain",label="Rain",row=3,parent="edits",unitLabel="mm/h",binding="rain");
    parameter FormField snow(control="snow",label="Snow, water equivalent",row=4,parent="edits",unitLabel="mm/h",binding="snow");
    parameter FormField hail(control="hail",label="Hail, water equivalent",row=5,parent="edits",unitLabel="mm/h",binding="hail");
    parameter FormField visibility(control="visibility",label="Visibility",row=6,parent="edits",unitLabel="m",binding="visibility",minimum=1.0,stepSize=1.0);
    parameter FormField low(control="low",label="Low clouds",row=7,parent="edits",unitLabel="%",binding="low",stepSize=1.0,maximum=100.0,scale=0.01);
    parameter FormField middle(control="middle",label="Middle clouds",row=8,parent="edits",unitLabel="%",binding="middle",stepSize=1.0,maximum=100.0,scale=0.01);
    parameter FormField high(control="high",label="High clouds",row=9,parent="edits",unitLabel="%",binding="high",stepSize=1.0,maximum=100.0,scale=0.01);
    parameter FormField temperature(control="temperature",label="Temperature",row=10,parent="edits",unitLabel="°C",binding="kelvin",minimum=-273.14,offset=273.15,stepSize=0.01);
    parameter FormField delay(control="delay",label="Delay",row=11,parent="edits",unitLabel="s",stepSize=0.01,initialValue="0");
    parameter FormField apply(control="apply",label="Apply overrides",row=12,parent="edits",kind="button");
    parameter FormField storm(control="storm",label="Start rainstorm",row=12,parent="edits",kind="button");
    parameter FormField clear(control="clear",label="Clear overrides",row=13,parent="edits",kind="button");
  end ForecastForm;

  record ReflectionLabels "Planar capture quality and causes of automatic changes"
    parameter String tiers[4]={"Full","Compact","Reflection only","Sky only"};
    parameter String deadlines="frame deadlines";
    parameter String headroom="steady headroom";
    parameter String crowded="crowded fleet";
  end ReflectionLabels;

  record ChartImage "North-up raster bounds in local east and north metres"
    parameter String file="chart.png" "Relative to the world's visualization assets";
    parameter Integer west;
    parameter Integer south;
    parameter Integer east;
    parameter Integer north;
  end ChartImage;

  record ChartLayer "Local survey and default fit of a world chart"
    extends ChartImage;
    parameter String world "Qualified Modelica world";
    parameter Boolean bathymetry=false "Tint depths below zero on survey images";
    parameter Integer span(min=1)=30 "Minimum width in metres at the default zoom";
  end ChartLayer;

  record ChartBackdrop "Additional imagery, from local to regional coverage"
    extends ChartImage;
    parameter String behind "Qualified world of the overlying chart";
  end ChartBackdrop;

  record ChartRunway "Surveyed pavement and light systems used by the chart and scenery"
    parameter String onChart "Qualified Modelica world";
    parameter String firstEnd;
    parameter String farEnd;
    parameter Real pavement[5] "East and north of first end (m), ENU angle (rad), length and width (m)";
    parameter Real inset[2](each unit="m")={0,0} "Threshold displacement from each end";
    parameter String edges="" "HIRL or MIRL";
    parameter String firstApproach="" "MALSR or REIL";
    parameter String farApproach="" "MALSR or REIL";
  end ChartRunway;

  record ChartLandmark "Label anchored to a survey point on a chart"
    parameter String layer "Qualified world of the chart layer";
    parameter String label;
    parameter Integer east=0 "Metres east of the world origin";
    parameter Integer north=0 "Metres north of the world origin";
  end ChartLandmark;

  record MapStyle "Common sizing in logical pixels"
    parameter Integer width(min=1)=304;
    parameter Integer height(min=1)=200;
    parameter Integer inset(min=0)=16;
    parameter Integer markerSize(min=1)=18;
    parameter Integer positionSize(min=1)=10;
    parameter String water="234957";
    parameter String runway="ffdf82" "Pavement symbol on the regional chart and vehicle map";
    parameter String approach="96fafd" "Dashed extensions of the runway axis";
    parameter String runwayOutline="071a25";
    parameter String runwayPavement="9a9068";
    parameter String runwayThreshold="fffff2";
    parameter String runwayCenter="49371c";
    parameter String runwayName="fff4c5";
    parameter String approachOutline="071a25bd" "sRGB with alpha";
    parameter Integer approachOpacity(min=0,max=255)=200 "Flight display approach alpha";
    parameter String movingAxis="ffffff" "Centerline on the heading-up flight display";
    parameter Integer extension(min=0)=5556 "Metres to draw beyond each landing threshold";
    parameter String position="ffbf5e";
    parameter String spawns="Spawns";
    parameter String fit="Fit all";
    parameter String follow="Follow";
    parameter String north="North up";
    parameter Integer zoomSteps(min=1)=4 "Number of doublings from the initial scale";
    parameter String zoomIn="Zoom in";
    parameter String zoomOut="Zoom out";
    parameter String distance="m from spawn";
    parameter String extent="m wide";
  end MapStyle;

  record TimingPhase "One category shared across the frame and simulation workers"
    parameter String phase "Stable timing key";
    parameter String label;
    parameter String color "Six-digit sRGB hex";
    parameter String pattern "Monochrome overlay";
  end TimingPhase;

  record TimeRange "Zero duration selects the latest observation"
    parameter Integer durationMs(min=0);
    parameter String label;
    parameter String hold;
  end TimeRange;

  record TimingStage "Map the name recorded in a draw sample to a timeline phase"
    parameter String stageName;
    parameter String category;
  end TimingStage;

  record PerformanceTimeline "Work, wall-clock intervals and missed deadlines"
    parameter Integer width(min=1)=490;
    parameter Integer targetHz(min=1)=60;
    parameter Integer initialMs(min=0)=2000;
    parameter Integer retentionMs(min=1)=12000 "Keep history across the longest window and delayed messages";
    parameter Integer historyLimit(min=1)=2048;
    parameter Integer paintLimit(min=1)=256;
    parameter Integer expiredLimit(min=1)=32;
    parameter Integer refreshMs(min=1)=500;
    parameter Integer sampleMs(min=1)=250;
    parameter Integer gpuHistoryMs(min=1)=1000;
    parameter Integer graceMs(min=0)=4 "Refresh phase and callback jitter allowance";
    parameter Integer stageLimit(min=1)=3;
    parameter Integer stageFloorUs(min=0)=100 "Omit draw stages below this duration from the detail line";
    parameter Integer stepMs(min=1)=10 "Ocean batch step when the worker supplies only a count";
    parameter String duckBatch="MicroDuck physics batch";
    parameter String waveBatch="Wave worker batch";
    parameter String missesHint="Completed tasks over deadline / measured in the selected interval";
    parameter String peakHint="Peak over {window} s · {ratio}% of deadline";
    parameter String misses="{late}/{measured} over · {window} s";
    parameter String bars="Timing bars";
    parameter String newStates="new states/s";
    parameter String fps="FPS";
    parameter String pace="× real time";
    parameter String target="target";
    parameter String interval="interval";
    parameter String over="over";
    parameter String paused="paused";
    parameter String measuring="measuring";
    parameter String water="water";
    parameter String expired="expired solver steps";
    parameter String pending="batch pending";
    parameter String gpuSample="GPU sample";
    parameter String stateHint="Frames showing a newer simulation timestamp per second. A frame can include multiple solver steps.";
    parameter String taskTime="ms per task";
    parameter String taskHint="Runs when requested. This task has no individual deadline.";
    parameter String peak="Peak hold";
    parameter String lane="Main thread · frame time";
    parameter String waiting="Waiting for a completed draw";
    parameter String idle="Unused budget";
    parameter String idleColor="354e60";
    parameter String move="Move performance timeline";
    parameter String moveHint="Drag to move, or use arrow keys. Home restores the default position.";
    parameter String legend="Timing categories for all bars";
    parameter String frame="Selected frame time breakdown";
    parameter String workers="Worker task timings";
    parameter TimeRange live(durationMs=0, label="Live · every frame", hold="Off");
    parameter TimeRange shortWindow(durationMs=2000, label="Worst · last 2 s", hold="2 s");
    parameter TimeRange longWindow(durationMs=10000, label="Worst · last 10 s", hold="10 s");
    parameter TimingPhase setup(phase="input", label="Setup & inputs", color="ffd49b", pattern="vertical");
    parameter TimingPhase control(phase="control", label="Control & AI", color="d7bcff", pattern="diagonal");
    parameter TimingPhase solve(phase="solve", label="Physics & solvers", color="f5df80", pattern="grid");
    parameter TimingPhase waves(phase="waves", label="Water & waves", color="78cfff", pattern="wave");
    parameter TimingPhase graphics(phase="graphics", label="Graphics & UI", color="89e2bf", pattern="checker");
    parameter TimingPhase audio(phase="audio", label="Audio", color="ffc4df", pattern="pulse");
    parameter TimingPhase io(phase="io", label="Readback & network", color="a0dfe5", pattern="dash");
    parameter TimingPhase other(phase="other", label="Other work", color="d8dfe3", pattern="dots");
    parameter TimingStage inputStage(stageName="simulation and inputs",category="input");
    parameter TimingStage audioStage(stageName="audio updates",category="audio");
    parameter TimingStage sprayStage(stageName="bow spray",category="waves");
    parameter TimingStage foamStage(stageName="foam and caustics",category="waves");
    parameter TimingStage captureStage(stageName="water captures",category="waves");
  end PerformanceTimeline;

  record SessionLayout "Logical pixels at the host text scale"
    parameter Integer headingWidth(min=240)=404;
    parameter Integer headingTitleSize(min=12)=20;
    parameter Integer headingTextSize(min=12)=14;
    parameter Integer headingGap(min=0)=6;
    parameter Integer dockWidth(min=240)=476;
    parameter Integer margin(min=0)=16;
    parameter Integer dockHeight(min=32)=52;
    parameter Integer panelInset(min=0)=12;
    parameter Integer tabHeight(min=32)=44;
    parameter Integer tabGap(min=0)=4;
    parameter Integer compactControlsHeight(min=240)=456
      "Limit the controls sheet on a narrow display so the camera subject remains visible";
    parameter Integer minMapHeight(min=240)=400;
    parameter Integer minTimelineHeight(min=240)=420;
  end SessionLayout;

  record ServiceRule "Derive a group of controls from the currently connected session services"
    parameter String enables;
    parameter String providers[:] "Direct service connections from the host";
    parameter Boolean requireAll=false "Require every listed service instead of any one";
  end ServiceRule;

  record PilotView "One way of joining a traffic pilot at its authored start"
    parameter String pilotLabel;
    parameter String camera="" "Fixed view when riding with a pilot";
    parameter Boolean observer=false "Use the pilot's assigned observation camera";
  end PilotView;

  record SessionLegend "Body-frame telemetry and standard gamepad bindings"
    parameter Integer periodMs(min=1)=100;
    parameter Integer precision(min=0)=1;
    parameter String controlNotices[6]={"","Enable","Disable","Armed","Active","—"};
    parameter String resetTrim="Reset trim";
    parameter Integer controlPrecision(min=0,max=12)=2;
    parameter String onLabel="On", offLabel="Off", unavailable="—";
    parameter String sessionTabs="Simulation", teamChannel="COM2", localSpeaker="(you)";
    parameter String coordinates[3]={"East","North","Up"};
    parameter String locationSeparator=" · " "Between the world and start point in detailed telemetry";
    parameter String unitLabel="m", heading="HDG", neutral="Inputs neutral";
    parameter String directions[8]={"N","NE","E","SE","S","SW","W","NW"};
    parameter String cameras[3]={"Orbit","On board","Overview"};
    parameter String duelCamera="Both aircraft";
    parameter String orbitHint="Drag to orbit · Scroll to zoom";
    parameter String moveHint="W A S D   Move    Q E   Down / up";
    parameter String walkHint="W A S D   Walk    R   Reset    V   Camera";
    parameter String waitHint="Waiting for the first simulation frame";
    parameter String restartHint="Switching restarts at {launch}.";
    parameter String controller="Controller";
    parameter String padName="Xbox";
    parameter String padCodes[19]={"PadLeftUp","PadLeftDown","PadLeftLeft","PadLeftRight","PadRightUp","PadRightDown","PadRightLeft","PadRightRight","PadA","PadB","PadX","PadY","PadLeftStick","PadRightStick","PadUp","PadDown","PadLB","PadRB","PadStart"};
    parameter String padLabels[19]={"LS ↑","LS ↓","LS ←","LS →","RS ↑","RS ↓","RS ←","RS →","A","B","X","Y","Press LS","Press RS","D-pad ↑","D-pad ↓","LB","RB","Start"};
    parameter String controllerHint="Xbox · LT / RT to look left or right · Both to look up · D-pad ← / → to switch views";
    parameter String buttons[14]={"PadA","PadB","PadX","PadY","PadLB","PadRB","menu","pause",
        "PadLeftStick","PadRightStick","PadUp","PadDown","previousCamera","cycleCamera"};
    parameter String overrides[14]={"","","","","","","","PadStart","","","","","",""}
      "Connected vehicle inputs with priority over the default session buttons";
    parameter String vertical[2]={"PadUp","PadDown"} "D-pad detents that take priority over changing view";
  end SessionLegend;

  record CameraControls "Orbit toolbar and observer translation in the local camera axes"
    parameter String title="Camera", selector="View", accessibleName="Camera view";
    parameter String previous="Previous", next="Next", lookUp="Look up", reset="Reset view";
    parameter String right="Numpad6", left="Numpad4", up="Numpad9", down="Numpad3";
    parameter String forward="Numpad8", backward="Numpad2";
    parameter String arrows[4]={"ArrowRight","ArrowLeft","ArrowUp","ArrowDown"};
    parameter Real legacyPitch(unit="rad")=0.12 "Convert saved ballast look from the older skipper reference";
  end CameraControls;

  record OrbitCamera "A selectable orbit about a root in the world or the selected entity"
    parameter String viewId, label;
    parameter String mode="orbit", anchor="root", frame="root";
    parameter Real forward[3]={1.0, 0.0, 0.0}, up[3]={0.0, 0.0, 1.0};
    parameter Real offset[3](each unit="m")={0.0, 0.0, 0.0};
    parameter Real angle(unit="rad"), tilt(unit="rad");
    parameter Real distance(unit="m", min=0);
    parameter Real minDistance(unit="m", min=0)=3.0, maxDistance(unit="m", min=0)=180.0;
    parameter Real fovDegrees(unit="deg", min=0, max=180)=48.0;
  end OrbitCamera;

  record SessionStartup "Completed barriers for one or more prepared Modelica sessions"
    parameter String phases[7]={"Loading Modelica","Unpacking the session",
      "Checking the prepared model","Connecting compiled equations",
      "Solving initial conditions","Preparing the first frame","Running"};
    parameter String preparation="Preparing Modelica";
    parameter String fleet="Loading aircraft";
    parameter String count="{ready} of {total} aircraft ready";
    parameter String label="Completed startup steps";
    parameter String seconds="s";
    parameter String rig="Loading articulation";
  end SessionStartup;

  model Default "Shared session layout. Hosts bind supported actions to their own devices."
    extends Appearance;
    parameter SessionLayout layout;
    parameter SessionStartup startup;
    parameter SessionLegend legend;
    parameter PilotView watchPilot(pilotLabel="Watch from tower", observer=true);
    parameter PilotView ridePilot(pilotLabel="Ride in cockpit", camera="cockpit");
    parameter PilotView flyManual(pilotLabel="Fly manually");
    parameter String fidelityOrder[:]={"medium","low","surrogate"}
      "Alternative physics choices after the default, followed by pack-specific options";
    parameter PerformanceTimeline profile;
    parameter WaveLegend waveKey;
    parameter CameraControls cameraControls;
    parameter OrbitCamera fallbackOrbit(viewId="orbit", label="Orbit", offset={0.0, 0.0, 1.0},
      angle=2.55, tilt=0.38, distance=11.0, minDistance=2.0, fovDegrees=50.0);
    parameter OrbitCamera gridOverview(viewId="overview", label="Grid overview",
      angle=-2.210796, tilt=0.523599, distance=33.0, minDistance=2.0);
    parameter OrbitCamera gridOverhead(viewId="overhead", label="Overhead",
      angle=1.570796, tilt=1.39, distance=25.0);
    parameter OrbitCamera gridGround(viewId="ground", label="Ground level", offset={0.0, 0.0, 0.15},
      angle=-2.210796, tilt=0.085, distance=19.0);
    parameter ServiceRule playerAccess(enables="players", providers={"players","traffic"});
    parameter ServiceRule pauseAccess(enables="playback", providers={"session","previewClock"});
    parameter ServiceRule audioAccess(enables="audio", providers={"effects","voice","atc","teamSpeech","wingSpeech"});
    parameter ServiceRule waveAccess(enables="waves", providers={"water","openWater"}, requireAll=true);
    parameter Widget controls(id="controls",
      iconPath="M3 7h8m5 0h5M3 17h3m5 0h10M16 7a2.5 2.5 0 1 1-5 0a2.5 2.5 0 1 1 5 0M11 17a2.5 2.5 0 1 1-5 0a2.5 2.5 0 1 1 5 0",
      label="Controls", role="tab", row=1, key="KeyH");
    parameter Widget players(id="players",
      iconPath="M2 20v-1a5 5 0 0 1 5-5h4a5 5 0 0 1 5 5v1M12.5 7.5a3.5 3.5 0 1 1-7 0a3.5 3.5 0 0 1 7 0M16 4.5a3.5 3.5 0 0 1 0 6M18 14a5 5 0 0 1 4 5v1",
      label="Players", role="tab", row=2, requiresService="players");
    parameter Widget instruments(id="instruments",
      iconPath="M3.8 18A10 10 0 1 1 20.2 18ZM12 14l5-5M5 13h1.5M7 8l1 1M12 6v1.5M19 13h-1.5",
      label="Instruments", role="tab", row=3);
    parameter Widget settings(id="settings",
      iconPath="M10 2h4l.7 2.6 2 .9L19 4.3l2.2 3.5-1.9 2v4.4l1.9 2-2.2 3.5-2.3-1.2-2 .9L14 22h-4l-.7-2.6-2-.9L5 19.7l-2.2-3.5 1.9-2V9.8l-1.9-2L5 4.3l2.3 1.2 2-.9ZM16 12a4 4 0 1 1-8 0a4 4 0 1 1 8 0",
      label="Settings", role="tab", row=4);
    parameter Widget menu(id="menu", gamepadHint="View",
      iconPath="M4 6h16M4 12h16M4 18h16",
      label="Menu", role="tab", row=5);

    parameter Widget minimize(id="minimize", label="Collapse", activeLabel="Expand", role="toggle", section="header", row=1, initialValue="false");
    parameter Widget close(id="close", dismissDrawer=true, label="Close", role="button", section="header", row=2);
    parameter Widget back(id="back", label="Back", role="button", section="header", row=3);

    parameter Widget dockToggle(id="dockToggle", label="Expand menu", activeLabel="Collapse menu", role="toggle", section="header", row=4);
    parameter Widget uiVisibility(id="uiVisibility", label="Hide or restore interface", role="toggle", section="header", row=5, key="F8");

    parameter Widget keyboard(id="keyboard", label="Keyboard shortcuts", role="group", section="controls", row=1);
    parameter Widget sticks(id="sticks", revealHeader=true, label="Show control inputs", role="toggle", section="controls", row=2, requiresService="commands", initialValue="false");

    parameter Widget timeline(id="timeline", dismissDrawer=true, label="Performance timeline", role="toggle", section="instruments", row=8, shortcut="Timing", initialValue="false", notify="timeline");
    parameter Widget compass(id="compass", label="Compass", role="toggle", section="instruments", row=2, shortcut="Compass", requiresService="pose", initialValue="false");
    parameter Widget map(id="map", dismissDrawer=true, label="Map and spawn points", role="toggle", section="instruments", row=3, shortcut="Map", requiresService="map", initialValue="false");
    parameter Widget telemetry(id="telemetry", revealHeader=true, rememberToggle=true, initialValue="false", label="Detailed telemetry", role="toggle", section="instruments", row=4, requiresService="pose");
    parameter Widget telemetryPosition(id="telemetryPosition", rememberToggle=true, initialValue="true", label="Position in telemetry", role="toggle", section="instruments", row=5, requiresService="pose");
    parameter Widget telemetryMotors(id="telemetryMotors", rememberToggle=true, initialValue="false", label="Motor speeds in telemetry", role="toggle", section="instruments", row=6, requiresService="tachometers");
    parameter Widget stats(id="stats", rememberToggle=true, initialValue="false", label="Show FPS", role="toggle", section="instruments", row=7);
    parameter Widget shortcuts(id="shortcuts", label="Toolbar shortcuts", role="group", section="instruments", row=9);
    parameter Widget defaults(id="defaults", label="Restore defaults", role="button", section="instruments", row=10);
    parameter Widget freeze(id="freeze", label="Freeze", activeLabel="Resume", role="toggle", section="timeline", row=1);
    parameter Widget clear(id="clear", label="Clear", role="button", section="timeline", row=2);

    parameter Widget view(id="view", label="Camera", role="group", section="settings", row=1);
    parameter Widget graphics(id="graphics", label="Graphics and performance", role="group", section="settings", row=2);
    parameter Widget environment(id="environment", label="Environment", role="group", section="settings", row=3);
    parameter Widget audio(id="audio", label="Audio", role="group", section="settings", row=4, requiresService="audio");
    parameter Widget display(id="display", label="Interface", role="group", section="settings", row=6);
    parameter Widget explorer(id="explorer", label="Model Explorer", role="group", section="settings", row=5, requiresService="explorer");
    parameter Widget cycleCamera(id="cycleCamera", dismissDrawer=true, gamepadHint="D-pad ← / →", label="Switch camera", role="button", section="view", row=1, key="KeyV", shortcut="View", requiresService="camera");
    parameter Widget resetCamera(id="resetCamera", dismissDrawer=true, label="Reset camera", role="button", section="view", row=2, requiresService="camera");
    parameter Widget diagnostics(id="diagnostics", label="Physics", role="group", section="instruments", row=1, requiresService="pose");
    parameter Widget physics(id="physics", label="Physics view", role="toggle", section="diagnostics", row=1, requiresService="pose", initialValue="false");
    parameter Widget bodyAxes(id="bodyAxes", label="Body axes", role="toggle", section="diagnostics", row=2, requiresService="pose", initialValue="true");
    parameter InspectionToggle sailPanels(id="sailPanels", label="Sail panels & battens", row=3, requiresService="sailPanels", initialValue="true");
    parameter InspectionToggle rigLines(id="rigLines", label="Rig & joints", row=4, requiresService="rigLines", initialValue="true");
    parameter InspectionToggle foilPanels(id="foilPanels", label="Rudder panels", row=5, requiresService="foilPanels", initialValue="true");
    parameter InspectionToggle hullSections(id="hullSections", label="Hull sections", row=6, requiresService="hullSections", initialValue="true");
    parameter InspectionToggle showLoads(id="showLoads", label="Forces", row=7, requiresService="showLoads", initialValue="true");
    parameter InspectionToggle waterGrid(id="waterGrid", label="Wave grid", row=8, requiresService="waves", pathLayer="pontoons", sampleMode="pontoons", initialValue="true");
    parameter Widget partLabels(id="partLabels", label="All part labels", role="toggle", section="diagnostics", row=9, requiresService="inspection", initialValue="false");
    parameter Widget waveLayer(id="waveLayer", label="Wave layer", role="selector", section="diagnostics", row=10, requiresService="waves", initialValue="surface");
    parameter InspectionToggle showMoments(id="showMoments", label="Moments", row=11, requiresService="showMoments", initialValue="true");
    parameter InspectionToggle panelPressure(id="panelPressure", label="Sail pressure", row=12, requiresService="panelPressure", initialValue="false");
    parameter InspectionToggle airFlow(id="airFlow", label="Apparent wind", row=13, requiresService="airFlow", initialValue="false");
    parameter InspectionToggle currentFlow(id="currentFlow", label="Water velocity", row=14, requiresService="currentFlow", initialValue="false");
    parameter Widget inspectPart(id="inspectPart", label="Inspect part", role="selector", section="diagnostics", row=15,
      requiresService="inspection", choiceSource="inspection", initialValue="overview");
    parameter InspectionToggle collisionShapes(id="collisionShapes", label="Body shapes & contacts",
      row=16, requiresService="collisionShapes", initialValue="true");
    parameter Widget worldCollisionShapes(id="worldCollisionShapes", label="World collision shapes",
      role="toggle", section="diagnostics", row=17, requiresService="collisionShapes", initialValue="false");
    parameter Widget renderer(id="renderer", label="Renderer", role="selector", section="graphics", row=1, key="F6", choiceSource="renderers");
    parameter Widget fidelity(id="fidelity", label="Physics fidelity", role="selector", section="graphics", row=3, requiresService="fidelity", choiceSource="fidelities", initialValue="full");
    parameter Widget deployment(id="deployment", role="output", section="graphics", row=6, requiresService="deployment",
      label="Solve graph · {covered}/{total} operations covered", activeLabel="Suggested deployment · CPU {cpu_nodes} · GPU {gpu_nodes} · {median_ns} ns including {transfers_ns} ns in transfers");
    parameter Widget execution(id="execution", role="output", section="graphics", row=7, requiresService="execution",
      label="CPU prediction {cpu_ns} ns · Measured {observed_ns} ns");
    parameter Widget mismatch(id="mismatch", role="output", section="graphics", row=8, requiresService="mismatch",
      label="Execution time differed from the prediction. Recalibration may help.");
    parameter Widget cadence(id="cadence", role="output", section="graphics", row=9, requiresService="cadence",
      label="Last measured scene · {fps} FPS · 95th percentile {p95} ms · {pace}× real time", activeLabel="Target met · {target} FPS");
    parameter Widget remeasure(id="remeasure", role="link", section="graphics", row=10, requiresService="calibration",
      label="Configure hardware", href="../library/?sim=1&hardware=1");
    parameter Widget graphicsStats(id="graphicsStats", mirrors="stats", label="Show FPS", role="toggle", section="graphics", row=5);
    parameter Widget quality(id="quality", label="Graphics quality", role="selector", section="graphics", row=2, initialValue="balanced", launchPreference=true);
    parameter Widget speed(id="speed", label="Simulation speed", role="selector", section="graphics", row=4, initialValue="1", requiresService="session");
    parameter Widget sky(id="sky", label="Time of day", role="selector", section="environment", row=1, initialValue="day");
    parameter Widget wind(id="wind", label="Wind speed", role="selector", section="environment", row=2, initialValue="site", requiresService="weather");
    parameter Widget windFrom(id="windFrom", label="Wind from", role="selector", section="environment", row=3, initialValue="site", requiresService="weather");
    parameter Widget waves(id="waves", label="Sea state", role="selector", section="environment", row=4, initialValue="0.45", requiresService="waves");
    parameter Widget conditions(id="conditions", label="Conditions", role="selector", section="environment", row=5, initialValue="site", requiresService="weather");
    parameter Widget season(id="season", label="Season", role="selector", section="environment", row=6,
      initialValue="auto", requiresService="weather", launchPreference=true);
    parameter Choice seasonAuto(owner="season",value="auto",label="Auto (date and latitude)");
    parameter Choice seasonSpring(owner="season",value="spring",label="Spring");
    parameter Choice seasonSummer(owner="season",value="summer",label="Summer");
    parameter Choice seasonAutumn(owner="season",value="autumn",label="Autumn");
    parameter Choice seasonWinter(owner="season",value="winter",label="Winter");
    parameter Choice siteWeather(owner="conditions",value="site",label="World or forecast");
    parameter WeatherProfile blueSky(value="clear",label="Clear sky",visibility=40000.0);
    parameter WeatherProfile scattered(value="scattered",label="Scattered clouds",low=0.35,high=0.12);
    parameter WeatherProfile overcast(value="overcast",label="Overcast",low=0.88,middle=0.54,high=0.55,visibility=15000.0);
    parameter WeatherProfile rainstorm(value="storm",label="Rainstorm",rain=18.0,low=1.0,middle=0.85,high=0.7,visibility=5000.0);
    parameter WeatherProfile fogBank(value="fog",label="Fog",low=0.55,visibility=350.0);
    parameter WeatherProfile snowfall(value="snow",label="Snow",snow=2.2,low=0.74,middle=0.8,high=0.3,visibility=2500.0);
    parameter Widget forecast(id="forecast", label="Forecast and clock", role="group", section="environment", row=7, requiresService="forecast");
    parameter ForecastForm weatherForm;
    parameter ReflectionLabels reflectionLabels;
    parameter Widget sound(id="sound", rememberToggle=true, label="Sound effects", role="toggle", section="audio", row=1, shortcut="Sound", initialValue="true", requiresService="effects");
    parameter Widget volume(id="volume", label="Effects volume", role="selector", section="audio", row=2, initialValue="50", requiresService="effects");
    parameter Widget voice(id="voice", rememberToggle=true, label="Cockpit voice alerts", role="toggle", section="audio", row=3, initialValue="true", requiresService="voice");
    parameter Widget radio(id="radio", label="Radio", role="group", section="instruments", row=9, shortcut="Radio", requiresService="radio");
    parameter Widget radioGenre(id="radioGenre", label="Genre", role="selector", choiceSource="genres", section="radio", row=1);
    parameter Widget radioTrack(id="radioTrack", label="Track", role="selector", choiceSource="music", section="radio", row=2);
    parameter Widget radioPlay(id="radioPlay", label="Play music", activeLabel="Pause music", role="toggle", section="radio", row=3);
    parameter Widget previousTrack(id="previousTrack", label="Previous", role="button", section="radio", row=4);
    parameter Widget nextTrack(id="nextTrack", label="Next", role="button", section="radio", row=5);
    parameter Widget shuffle(id="shuffle", label="Shuffle", role="toggle", section="radio", row=6);
    parameter Widget musicVolume(id="musicVolume", sliderMaximum=100, label="Music volume", role="selector", section="radio", row=7, initialValue="25");
    parameter Widget atcVolume(id="atcVolume", label="ATC volume", role="selector", section="audio", row=5, initialValue="75", requiresService="atc");
    parameter Widget pilotVoice(id="pilotVoice", label="ATC pilot voice", role="selector", section="audio", row=6, initialValue="Adam", requiresService="atc");
    parameter Widget towerVoice(id="towerVoice", label="Tower voice", role="selector", section="audio", row=7, initialValue="Michael", requiresService="atc");

    parameter Widget ownVoice(id="ownVoice", label="My COM2 voice", role="selector", section="audio", row=8, initialValue="am_michael",
      requiresService="teamSpeech", enabledBy="speechMode", notify="speech");
    parameter Widget wingVoice(id="wingVoice", label="Wingmate voice", role="selector", section="audio", row=9, initialValue="af_heart",
      requiresService="wingSpeech", enabledBy="speechMode", notify="speech", swapWith="ownVoice");
    parameter Widget speechMode(id="speechMode", label="COM2 speech", role="selector", section="audio", row=10, initialValue="auto",
      requiresService="teamSpeech", unavailableValue="recorded", launchPreference=true, notify="speech");

    parameter Widget pause(id="pause", dismissDrawer=true, gamepadHint="Menu", label="Pause", activeLabel="Resume", role="toggle", section="menu", row=1, key="F7", shortcut="Pause", requiresService="playback");
    parameter Widget respawn(id="respawn", dismissDrawer=true, label="Respawn", role="button", section="menu", row=2, key="Home", shortcut="Respawn", requiresService="session");
    parameter Widget spawn(id="spawn", label="Change spawn point", role="group", section="menu", row=3, requiresService="map");
    parameter Widget npc(id="npc", label="Spawn NPC", role="group", section="players", row=1, requiresService="traffic");
    parameter Widget mainMenu(id="mainMenu", drawerKey="back", label="Main menu", role="button", section="menu", row=5, key="Escape", shortcut="Menu");

    parameter Choice fullPhysics(owner="fidelity", value="full", label="High (full)");
    parameter GraphicsChoice low(value="low",label="Low",target=20,pixels=1050000,ratio=1.0,
      capture=.625,mesh=96,sky=1,foam=320,detail=1,shadow=0,shafts=0,multisample=false,
      previewLimit=1.0,previewScale=.75,flightLimit=.8,touchLimit=1.0,traceScale=.70,clouds=0,
      vertexSlope=true,compactReflection=true,skipCaptures=true,
      description="Sky reflections, shoreline foam and hull wakes.");
    parameter GraphicsChoice balanced(value="balanced",label="Balanced",target=10,pixels=2073600,
      ratio=1.0,capture=1.0,mesh=136,sky=2,foam=512,detail=2,shadow=2048,shafts=6,
      compactReflection=true,compactOnMobile=true,
      description="Compact scene reflections and moderate wave detail.");
    parameter GraphicsChoice high(value="high",label="High",target=5,pixels=3686400,ratio=1.5,
      capture=1.75,mesh=192,sky=3,foam=768,detail=3,shadow=4096,shafts=14,
      previewLimit=2.0,flightLimit=1.5,touchLimit=1.5,traceScale=1.25,clouds=2,surfaceSamples=2,
      description="Full water detail and higher resolution.");
    parameter WaterEffects waterEffects;

    parameter Choice realTime(owner="speed", value="1", label="Real time");
    parameter Choice speed15(owner="speed", value="1.5", label="1.5x");
    parameter Choice speed2(owner="speed", value="2", label="2x");
    parameter Choice speed4(owner="speed", value="4", label="4x");
    parameter Choice speed8(owner="speed", value="8", label="8x");
    parameter Choice speed10(owner="speed", value="10", label="10x");
    parameter Choice speed16(owner="speed", value="16", label="16x");
    parameter Choice speed20(owner="speed", value="20", label="20x");
    parameter Choice speed32(owner="speed", value="32", label="32x");
    parameter Choice speed64(owner="speed", value="64", label="64x");
    parameter Choice slow(owner="speed", value="0.5", label="Half speed");
    parameter Choice slowMotion(owner="speed", value="0.1", label="1/10 speed");
    parameter Choice inspectMotion(owner="speed", value="0.01", label="1/100 speed");

    parameter SkyChoice day(value="day", label="Day", wire="Day", preset=0, stars=false);
    parameter SkyChoice sunset(value="sunset", label="Sunset", wire="Sunset", preset=1);
    parameter SkyChoice moon(value="moonlit", label="Moonlit", wire="Moonlit", preset=2);
    parameter SkyChoice night(value="night", label="Night", wire="Night", preset=3);
    parameter SkyChoice skyClock(value="clock", label="Simulation clock", wire="Clock", preset=5, animated=true, needsObserver=true);
    parameter SkyChoice cycle(value="cycle", label="Day and night", wire="Cycle", preset=4, animated=true);
    parameter Choice localWind(owner="wind", value="site", label="From weather");
    parameter Choice calm(owner="wind", value="0", label="Calm");
    parameter Choice breeze(owner="wind", value="5", label="5 m/s");
    parameter Choice fresh(owner="wind", value="9", label="9 m/s");
    parameter Choice strong(owner="wind", value="12", label="12 m/s");
    parameter Choice localDirection(owner="windFrom", value="site", label="From weather");
    parameter Choice windN(owner="windFrom", value="0", label="North");
    parameter Choice windNE(owner="windFrom", value="45", label="Northeast");
    parameter Choice windE(owner="windFrom", value="90", label="East");
    parameter Choice windSE(owner="windFrom", value="135", label="Southeast");
    parameter Choice windS(owner="windFrom", value="180", label="South");
    parameter Choice windSW(owner="windFrom", value="225", label="Southwest");
    parameter Choice windW(owner="windFrom", value="270", label="West");
    parameter Choice windNW(owner="windFrom", value="315", label="Northwest");
    parameter Choice overview(owner="inspectPart", value="overview", label="Overview");
    // With no eligible overlays the wave grid displays the combined surface.
    parameter WaveChoice autoWaves(value="auto", label="Automatic", samples=true);
    parameter WaveChoice hullWaves(value="pontoons", label="Hull water samples", requiresLayer="pontoons", samples=true);
    parameter WaveChoice allWaves(value="all", label="All fields", samples=true, wind=true, swell=true, near=true);
    parameter WaveChoice combinedWaves(value="surface", label="Surface height");
    parameter WaveChoice nearWaves(value="near", label="Local displacement wake", requiresLayer="near", near=true);
    parameter WaveChoice contourWaves(value="contours", label="Wake contours", requiresLayer="near", contours=true);
    parameter WaveChoice windWaves(value="wind", label="Wind sea", wind=true);
    parameter WaveChoice swellWaves(value="swell", label="Swell", swell=true);
    parameter Choice smoothWater(owner="waves", value="0", label="Smooth");
    parameter Choice slightSea(owner="waves", value="0.2", label="Slight");
    parameter Choice moderateSea(owner="waves", value="0.45", label="Moderate");
    parameter Choice roughSea(owner="waves", value="0.75", label="Rough");
    parameter Choice heavySea(owner="waves", value="1", label="Heavy");

    parameter Choice quiet(owner="volume", value="10", label="10%");
    parameter Choice soft(owner="volume", value="25", label="25%");
    parameter Choice normal(owner="volume", value="50", label="50%");
    parameter Choice loud(owner="volume", value="75", label="75%");
    parameter Choice fullVolume(owner="volume", value="100", label="100%");

    parameter Choice pilotAdam(owner="pilotVoice", value="Adam", label="Adam");
    parameter Choice pilotSarah(owner="pilotVoice", value="Sarah", label="Sarah");
    parameter Choice towerMichael(owner="towerVoice", value="Michael", label="Michael");
    parameter Choice towerAlloy(owner="towerVoice", value="Alloy", label="Alloy");
    parameter Choice atcOff(owner="atcVolume", value="0", label="Off");
    parameter Choice atcQuiet(owner="atcVolume", value="10", label="10%");
    parameter Choice atcSoft(owner="atcVolume", value="25", label="25%");
    parameter Choice atcNormal(owner="atcVolume", value="50", label="50%");
    parameter Choice atcLoud(owner="atcVolume", value="75", label="75%");
    parameter Choice ownMichael(owner="ownVoice", value="am_michael", label="Michael");
    parameter Choice ownPuck(owner="ownVoice", value="am_puck", label="Puck");
    parameter Choice ownFenrir(owner="ownVoice", value="am_fenrir", label="Fenrir");
    parameter Choice ownHeart(owner="ownVoice", value="af_heart", label="Heart");
    parameter Choice ownEmma(owner="ownVoice", value="bf_emma", label="Emma");
    parameter Choice ownBella(owner="ownVoice", value="af_bella", label="Bella");
    parameter Choice ownNicole(owner="ownVoice", value="af_nicole", label="Nicole");
    parameter Choice ownSarah(owner="ownVoice", value="af_sarah", label="Sarah");
    parameter Choice speechLive(owner="speechMode", value="auto", label="Kokoro · WebGPU / CPU", requiresLayer="liveSpeech");
    parameter Choice speechCpu(owner="speechMode", value="cpu", label="Kokoro · CPU", requiresLayer="liveSpeech");
    parameter Choice speechBank(owner="speechMode", value="recorded", label="Recorded", enablesDependents=false);
    parameter Choice speechOff(owner="speechMode", value="off", label="Off", enablesDependents=false);
    parameter Choice atcFull(owner="atcVolume", value="100", label="100%");

    parameter Choice musicQuiet(owner="musicVolume", value="10", label="10%");
    parameter Choice musicSoft(owner="musicVolume", value="25", label="25%");
    parameter Choice musicNormal(owner="musicVolume", value="50", label="50%");
    parameter Choice musicLoud(owner="musicVolume", value="75", label="75%");
    parameter Choice musicFullVolume(owner="musicVolume", value="100", label="100%");
  end Default;

  record Theme "Semantic colors in sRGB"
    extends Choice(final owner="theme");
    parameter String canvas;
    parameter String panel;
    parameter String field;
    parameter String line;
    parameter String text;
    parameter String muted;
    parameter String accent;
    parameter String onAccent;
    parameter String highlight;
  end Theme;

  record Dialog "Modal form in logical pixels"
    extends Widget(final role="dialog");
    parameter Integer width(min=240)=494;
    parameter Integer inset(min=0)=24;
    parameter Integer gap(min=0)=12;
    parameter Integer fontSize(min=12)=15;
    parameter Integer target(min=32)=44;
    parameter Integer margin(min=0)=10 "Clearance from the edge of the viewport";
    parameter Integer compactWidth(min=1)=440;
    parameter Integer compactHeight(min=1)=560;
    parameter Integer compactInset(min=0)=12;
    parameter Integer compactGap(min=0)=6;
    parameter Integer inlineWidth(min=1)=520 "Use inline labels on a short, wide viewport";
    parameter Integer inlineLabelWidth(min=1)=140;
    parameter Integer swatchHeight(min=0)=63 "Additional space for palette preview";
    parameter Integer actionWidth(min=32)=116;
  end Dialog;

  partial model Colors "Theme picker and color choices shared across interfaces"
    parameter Widget palette(id="theme", label="Theme", role="selector", row=1, initialValue="ocean", sharedPreference=true);
    parameter Theme ocean(value="ocean", label="Ocean", canvas="#081C28", panel="#102D3C", field="#183D50", line="#355668", text="#F0F9FF", muted="#AEC7D5", accent="#7EE1CC", onAccent="#07292B", highlight="#FFB454");
    parameter Theme daylight(value="daylight", label="Daylight", canvas="#DCE8EF", panel="#FFFFFF", field="#ECF2F7", line="#B8CBD8", text="#102834", muted="#445E70", accent="#006C66", onAccent="#FFFFFF", highlight="#BA5200");
    parameter Theme contrast(value="contrast", label="Contrast", canvas="#030405", panel="#091017", field="#19202B", line="#A2AEBC", text="#FFFFFF", muted="#E3EAF1", accent="#FFE05C", onAccent="#171202", highlight="#64DDFB");
  end Colors;

  partial model Appearance "Personal theme and scaling for simulator surfaces"
    extends Colors(palette(section="display"));
    parameter Widget scale(id="scale", label="Text size", role="selector", section="display", row=2, initialValue="100", sharedPreference=true);
    parameter Choice regular(owner="scale", value="100", label="100%");
    parameter Choice large(owner="scale", value="125", label="125%");
    parameter Choice largest(owner="scale", value="150", label="150%");
  end Appearance;

  model DisplayOptions "Local display preferences with a reversible preview"
    parameter Dialog display(id="display", label="Display options", row=1);
    extends Appearance;
    parameter Widget device(id="device", label="GUI rendering", role="selector", section="display", row=3, initialValue="auto");
    parameter Choice automatic(owner="device", value="auto", label="Auto");
    parameter Choice hardware(owner="device", value="gpu", label="GPU");
    parameter Choice software(owner="device", value="cpu", label="CPU");
    parameter Widget stats(id="stats", label="Show frame rate", role="toggle", section="display", row=4, initialValue="false");
    parameter Widget reset(id="reset", label="Reset", role="reset", section="display", row=5);
    parameter Widget cancel(id="cancel", label="Cancel", role="cancel", section="display", row=5, key="Escape");
    parameter Widget apply(id="apply", label="Apply", role="submit", section="display", row=5, key="Enter");
  end DisplayOptions;

  record Renderer "A viewport choice. Only the browser hosts Three.js."
    parameter String value;
    parameter String label;
    parameter Boolean native=true;
  end Renderer;

  record Sidebar "Persistent navigation shared by all pages in a section"
    extends Widget(final role="sidebar");
    parameter String preference "Shared key for the collapsed state";
    parameter String edge="left" "Left or right edge of the content area";
  end Sidebar;

  partial model LibraryNavigation "Stable page order, links and preferences in the library"
    extends Colors(palette(section="libraryNav"));
    parameter Sidebar navigation(id="libraryNav",row=1,label="Library",preference="rumoca.library.sidebar");
    parameter Widget collapse(id="collapseNav",role="toggle",section="libraryNav",row=1,label="Collapse sidebar",activeLabel="Expand sidebar");
    parameter Widget entities(id="entities",role="tab",section="libraryNav",row=2,label="Entities",choiceSource="Entities",href="./#entities");
    parameter Widget worlds(id="worlds",role="tab",section="libraryNav",row=3,label="Worlds",choiceSource="Worlds",href="./#worlds");
    parameter Widget systems(id="systems",role="tab",section="libraryNav",row=4,label="Systems",choiceSource="Systems",href="./#systems",requiresService="reference");
    parameter Widget components(id="components",role="tab",section="libraryNav",row=5,label="Components",choiceSource="Components",href="./#components",requiresService="reference");
    parameter Widget docs(id="docs",role="link",section="libraryNav",row=6,label="Modelica reference",href="reference.html");
    parameter Widget sounds(id="sounds",role="link",section="libraryNav",row=7,label="Shared audio",href="audio.html");
    parameter Widget launch(id="launch",role="link",section="libraryNav",row=8,label="Rumoca Lab",href="../sim/?menu=1");
    parameter Widget download(id="download",role="download",section="libraryNav",row=9,label="Download library");
    parameter Widget standard(id="standard",role="download",section="libraryNav",row=10,label="Download Standard Pack");
    parameter Widget notices(id="notices",role="resource",section="libraryNav",row=11,label="Project notices",href="NOTICE.txt");
    parameter Widget license(id="license",role="resource",section="libraryNav",row=12,label="Project license",href="LICENSE.txt");
    parameter Widget repository(id="repository",role="resource",section="libraryNav",row=13,label="GitHub repository",href="https://github.com/CogniPilot/rumoca");
  end LibraryNavigation;

  model ModelBrowser "Browse library models or select a placement for the launcher"
    parameter Widget title(id="title",role="title",row=1,label="Model browser");
    extends LibraryNavigation;
    parameter Widget audioKind(id="audioKind",section="sounds",row=1,role="selector",label="Audio type",choiceSource="audioKind",initialValue="Music");
    parameter Choice audioMusic(owner="audioKind",value="Music",label="Music");
    parameter Choice audioEffects(owner="audioKind",value="Effects",label="Sound effects");
    parameter Widget audioSearch(id="audioSearch",section="sounds",row=1,role="search",label="Search audio",activeLabel="Search by title, artist, tag or license");
    parameter Widget musicOrder(id="musicOrder",section="sounds",row=1,role="selector",label="Sort by",choiceSource="musicOrder",initialValue="genre",requiresService="Music");
    parameter Choice genreOrder(owner="musicOrder",value="genre",label="Genre");
    parameter Choice titleOrder(owner="musicOrder",value="title",label="Title");
    parameter Choice artistOrder(owner="musicOrder",value="artist",label="Artist");
    parameter Widget effectOrder(id="effectOrder",section="sounds",row=1,role="selector",label="Sort by",choiceSource="effectOrder",initialValue="title",requiresService="Effects");
    parameter Choice effectTitle(owner="effectOrder",value="title",label="Title");
    parameter Choice effectArtist(owner="effectOrder",value="artist",label="Artist");
    parameter Choice effectTag(owner="effectOrder",value="tags",label="Tag");
    parameter Widget audioCount(id="audioCount",section="sounds",row=2,role="status",label="recording",activeLabel="recordings");
    parameter Widget recordings(id="recordings",section="sounds",row=3,role="gallery",label="Browse recordings",activeLabel="No matching recordings");
    parameter Widget audioError(id="audioError",section="sounds",row=2,role="status",label="The audio library could not be loaded.");
    parameter Widget audioCredits(id="audioCredits",section="sounds",row=1,role="link",label="Recording credits and licenses",href="audio/README.md");
    parameter Widget search(id="search",role="search",row=3,label="Search models",activeLabel="Search by name or Modelica class");
    parameter Widget tag(id="tag",role="selector",row=3,label="Tag",choiceSource="tags",activeLabel="All tags");
    parameter Widget sort(id="sort",role="selector",row=3,label="Sort by",choiceSource="sort",initialValue="name");
    parameter Choice name(owner="sort",value="name",label="Name");
    parameter Choice sortType(owner="sort",value="type",label="Type");
    parameter Choice relevance(owner="sort",value="recommended",label="Recommended");
    parameter Widget types(id="types",role="filter",section="entities",row=4,label="Entity type",activeLabel="All types",choiceSource="types");
    parameter Choice planes(owner="types",value="Aircraft",label="Aircraft");
    parameter Choice fixedWing(owner="types",value="Fixed wing",label="Aircraft");
    parameter Choice multirotors(owner="types",value="Multirotor",label="Aircraft");
    parameter Choice cars(owner="types",value="Ground vehicle",label="Ground vehicles");
    parameter Choice sailing(owner="types",value="Sailboat",label="Watercraft");
    parameter Choice boats(owner="types",value="Powerboat",label="Watercraft");
    parameter Choice subs(owner="types",value="Submarine",label="Watercraft");
    parameter Choice robots(owner="types",value="Humanoid",label="Robots");
    parameter Choice sensors(owner="types",value="Sensor",label="Sensors");
    parameter Choice people(owner="types",value="Character",label="People");
    parameter Choice divers(owner="types",value="Diver",label="People");
    parameter Choice birds(owner="types",value="Bird",label="Wildlife");
    parameter Choice animals(owner="types",value="Marine animal",label="Wildlife");
    parameter Choice marine(owner="types",value="Marine",label="Marine equipment");
    parameter Widget ready(id="ready",role="toggle",row=5,label="Interactive only",requiresService="placement");
    parameter Widget clearFilters(id="clearFilters",role="button",row=5,label="Clear filters");
    parameter Widget count(id="count",role="status",row=5,label="model",activeLabel="models");
    parameter Widget cards(id="cards",role="gallery",row=6,label="Browse models",activeLabel="No matching models");
    parameter Widget details(id="details",role="action",row=7,label="Model details",activeLabel="Close model details");
    parameter Widget documentation(id="documentation",section="details",role="title",row=1,label="Documentation");
    parameter Widget port(id="port",section="details",role="link",row=2,label="Port");
    parameter Widget slot(id="slot",section="details",role="link",row=2,label="Slot");
    parameter Widget member(id="member",section="details",role="column",row=3,label="Member");
    parameter Widget signature(id="signature",section="details",role="column",row=3,label="Port declaration");
    parameter Widget fieldDescription(id="fieldDescription",section="details",role="column",row=3,label="Description");
    parameter Widget library(id="library",role="link",row=8,label="Model library",href="index.html",requiresService="placement");
    parameter Widget active(id="active",role="status",row=9,label="Interactive",requiresService="placement");
    parameter Widget passive(id="passive",role="status",row=9,label="Simulation",requiresService="placement");
    parameter Widget preview(id="preview",role="status",row=9,label="Preview",requiresService="placement");
    parameter Widget clearEntity(id="clearEntity",role="button",row=10,label="No entity",activeLabel="Free camera",requiresService="placement");
    parameter Widget configure(id="configure",role="title",row=11,label="Configure",activeLabel="Explore world",requiresService="placement");
    parameter Widget viewPreview(id="viewPreview",role="action",row=12,label="Open preview",requiresService="placement");
    parameter Widget match(id="match",role="action",row=13,label="Watch 2 vs 2 dogfight",requiresService="placement");
    parameter Widget optionsLink(id="optionsLink",role="link",row=14,label="Advanced setup",requiresService="placement");
    parameter Widget related(id="related",role="disclosure",row=15,label="Source and resources");
    parameter Widget modelCredits(id="modelCredits",role="disclosure",row=16,label="Credits and licenses",activeLabel="Project license");
    parameter Widget closeDetails(id="closeDetails",role="button",row=17,label="Close");
    parameter Widget sessionSource(id="sessionSource",role="disclosure",row=18,label="Modelica scenario");
    parameter Widget saveScene(id="saveScene",role="download",row=18,label="Download .mo");
    parameter Widget openScene(id="openScene",role="action",row=18,label="Open scenario",activeLabel="Choose a scenario installed with this catalog.");
    parameter Widget worldPicker(id="worldPicker",role="link",row=18,label="Choose a world");
  end ModelBrowser;

  record HardwareSetup "Local calibration of presentation tasks. Camera looks east in a Y-up scene."
    parameter String title="Configure hardware";
    parameter String cpu="Processor";
    parameter String gpu="Graphics adapter";
    parameter String survey="Ground lighting";
    parameter String timings="Time per frame";
    parameter String close="Close";
    parameter String measuring="Measuring performance…";
    parameter String unavailable="Unavailable";
    parameter String retry="Measure again";
    parameter String reset="Reset";
    parameter String automatic="Automatic";
    parameter String processor="CPU";
    parameter String graphics="GPU";
    parameter String device="Device";
    parameter String threads="Logical processors";
    parameter String saved="Saved on this device";
    parameter String unsaved="Settings could not be saved";
    parameter String host="CPU work";
    parameter String total="Ready to draw";
    parameter String cores="Physical cores";
    parameter String system="System";
    parameter String features="Features";
    parameter String adapters="Graphics adapters";
    parameter String details="Technical details";
    parameter String previous="Previous";
    parameter String next="Next";
    parameter String active="Active";
    parameter String driver="Driver";
    parameter String limits="Limits";
    parameter String memory="Memory estimate";
    parameter String hiddenName="Name hidden by browser";
    parameter String intro="Lab measures local operations and data transfers to estimate how long each part of a simulation will take.";
    parameter String note="Purdue Airport · 1920 × 1080 · Median of seven passes, including the upload or dispatch.";
    parameter String day="Day";
    parameter String night="Night";
    parameter String lighting="Lighting";
    parameter String plan="Scheduled on";
    parameter String logical="logical processors";
    parameter String display="Display";
    parameter String shared="Shared memory";
    parameter String supported="Supported";
    parameter String limited="Unavailable";
    parameter String defaultPlan="Use automatic settings";
    parameter String defaultStatus="Using automatic settings";
    parameter String measured="Measured locally";
    parameter String local="Available for other models in this browser.";
    parameter String failed="Measurement failed";
    parameter String units="ms";
    parameter String build="Execution mode";
    parameter String precompiled="Precompiled";
    parameter String optimized="Optimize hardware";
    parameter String nativeExplain="Lab uses the local hardware profile to plan supported work. The first measurement takes longer. Both modes compile the simulation for this CPU.";
    parameter String transfers="Transfer time";
    parameter String cpuTitle="CPU and memory";
    parameter String gpuTitle="GPU and data transfers";
    parameter String ready="Hardware check complete";
    parameter String readyTip="Choose a vehicle and world, then select Optimize hardware to use your results.";
    parameter String quick="Start quickly with the standard build.";
    parameter String how="How Lab decides";
    parameter String help="The scheduler estimates execution and data movement from individual operations. The optional lighting check runs a separate example. Its timings are excluded from the model.";
    parameter String kernels="GPU compute";
    parameter String upload="Upload";
    parameter String readback="Readback";
    parameter String size="Size";
    parameter String layout="Workgroup";
    parameter String lanes="Lanes";
    parameter String steps="Operations";
    parameter String checked="Checked output";
    parameter String estimate="Estimated";
    parameter String atLoad="Measure on first load";
    parameter String calibration="Calibrating hardware";
    parameter String explain="Lab uses local measurements to estimate where the simulation can run fastest. Planning adds startup time. The browser runs the simulation on the CPU.";
    parameter String compile="Compiling the selected Modelica simulation";
    parameter String sequential="Sequential read";
    parameter String stride="64-byte stride";
    parameter String chase="Dependent read";
    parameter String map="Arithmetic chain";
    parameter String workingSet="Working set";
    parameter String memoryTime="Memory access · ns per read";
    parameter String operations="Arithmetic · ns per element";
    parameter String measurements="Hardware measurements";
    parameter String run="Run";
    parameter String testScene="Test scene";
    parameter String target="Target frame rate";
    parameter String recommended="Recommended quality";
    parameter String apply="Apply";
    parameter String cancel="Cancel";
    parameter String validation="Independent check";
    parameter String graph="Solve graph";
    parameter String warningLabel="Execution time differed from the prediction. Recalibration may help.";
    parameter String recalibrate="Recalibrate";
    parameter String observed="Measured";
    parameter String expected="Predicted";
    parameter String deploy="Suggested deployment";
    parameter String planning="Planning the simulation";
    parameter String coverage="Operations covered";
    parameter String nativePlan="Solve block estimates only. Sessions use the native CPU backend.";
    parameter String webPlan="Estimates cover priced operations and transfers. The simulation runs on the CPU in WebAssembly. Only measured precisions can be compared.";
    parameter String heldOut="Lighting check";
    parameter String modelInfo="The profile can be used with other models. Export it to run predictions with rumoca sim hardware.";
    parameter String download="Save hardware profile";
    parameter String browserPrivacy="The profile contains platform, adapter and timing information.";
    parameter String measuredCount="Measurements";
    parameter String workloads="Primitive operations";
    parameter String slice="Per evaluation";
    parameter String transfer="Transfers";
    parameter String presetHint="Tested during this session";
    parameter String exportProfile="Export profile";
    parameter String exported="Profile saved";
    parameter String atomicReduction="Atomic reduction";
    parameter String treeReduction="Tree reduction";
    parameter String orderedSum="Ordered sum";
    parameter String matmul="Matrix multiplication";
    parameter String tile="Tile";
    parameter String precision="Precision";
    parameter String jitter="95th percentile";
    parameter String modelFit="Timing predictions";
    parameter String fit="Method";
    parameter String error="Validation error";
    parameter String prediction="Estimated sweep";
    parameter String precisionHint="Lab tests predictions on sizes excluded from training. Larger errors mean less reliable estimates.";
    parameter String noTarget="No measured preset met this target";
    parameter String warming="Warming up";
    parameter String testing="Testing";
    parameter String optimize="Optimizing for this device";
    parameter String localCount="Local simulations";
    parameter String reference="Last measured scene";
    parameter String firstRun="Run the scene to measure frame times";
    parameter String fps="FPS";
    parameter String quality="Graphics quality";
    parameter String frames="Frames";
    parameter String pace="Real time";
    parameter String p95="95th percentile";
    parameter String budget="Frame budget";
    parameter Integer targets[3]={30,60,120};
    parameter Integer targetHz=60;
    parameter Real warmup=4.0;
    parameter Real duration=5.0;
    parameter Real transition=1.0;
    parameter Real daySun=1.0;
    parameter Real cutoffSun=0.065;
    parameter String source="lafayette";
    parameter Integer samples(min=1)=7;
    parameter Real view[25]={0,0,0,1, 0,1.6,0,0, 0.9,0,0,0, 0,-1920,0,4200,
      -4200,1200,0,1.1,-0.15,24000,1920,1080,1};
  end HardwareSetup;

  record CatalogRule "Gate public catalog entries by kind and tag"
    parameter String catalogTag;
    parameter String forKind="" "Empty applies to every kind";
    parameter Boolean required "Require this tag when true, exclude it when false";
    parameter Boolean packageOnly=false "Omit library classes without a launchable package";
    parameter Boolean showTag=false "Include the tag in public labels and search";
  end CatalogRule;

  record PlacementText "Catalog and component inspector"
    parameter String none="None";
    parameter String empty="Empty World";
    parameter String entity="Choose entity";
    parameter String suggested="Suggested here";
    parameter String allEntities="All entities";
    parameter String otherEntities="Other entities";
    parameter String world="Choose world";
    parameter String spawn="Choose spawn point";
    parameter String preview="Scene preview";
    parameter String disconnected="No connected controller";
    parameter String missing="Missing";
    parameter String scenario="Modelica scenario available";
    parameter String free="Free camera";
    parameter String entities="Entities";
    parameter String system="System";
    parameter String placement="Placement";
    parameter String grid="Ground grid";
    parameter String spacing="Grid spacing (m)";
    parameter String edit="Edit character";
    parameter String camera="camera";
    parameter String unknown="Unknown catalog placement.";
    parameter String unknownWorld="This page does not present a world.";
    parameter String unknownEntity="Unknown entity.";
    parameter String noSimulation="Simulation is unavailable.";
    parameter String noCatalog="The model catalog is unavailable.";
    parameter String noRoomName="A room needs a name.";
    parameter String noProtocol="This world states no multiplayer protocol.";
    parameter String selectSpawn="Choose an available spawn point.";
    parameter String selectEntity="Choose an entity to export a Modelica scenario.";
    parameter String heldVessel="This world holds its own vessel, so it has no scenario file.";
    parameter String incompatible="Choose a world, a compatible entity and a spawn point.";
    parameter String invalidScenario="Choose a scenario saved from Rumoca Lab.";
    parameter String missingWorld="This scenario’s world is unavailable in this viewer.";
    parameter String movedSite="The saved coordinates no longer match this world’s spawn point.";
    parameter String missingEntity="This scenario’s entity is unavailable in this world.";
    parameter String unavailable="This entity is unavailable in this world.";
    parameter String rooms="This world has no multiplayer rooms.";
    parameter String blocked="The spawn area is occupied.";
    parameter String invalid="The asset pack has invalid spawn coordinates.";
  end PlacementText;

  record Wardrobe "Fitted actor surfaces and packed sRGB swatches"
    parameter String title="Create character", spawn="Spawn actor", back="Back";
    parameter String outfit="Outfit", color="Color", hair="Hair", skin="Skin";
    parameter String shirts[2]={"clothing_tshirt","clothing_hoodie"};
    parameter String shirtLabels[2]={"T-shirt","Hoodie"};
    parameter String hairMeshes[7]={"hair_short02","hair_short04","hair_long01","hair_ponytail01",
      "hair_bob01","hair_afro01",""};
    parameter String hairLabels[7]={"Short","Cropped","Long","Ponytail","Bob","Afro","Shaved"};
    parameter String bodyNode="Body", skinMaterial="Skin", eyeMaterial="Iris", browMaterial="Eyebrows";
    parameter Integer hiddenBrows=3;
    parameter Integer defaultHair[2]={1,4} "Default style by body";
    parameter Integer hairChoices[7]={0,7,5,4,2,6,3}
      "Appearance hair choice to mesh slot, zero uses the body default";
    parameter Integer skinChoices[3]={3,1,2} "Appearance skin choice to palette slot";
    parameter String colorLabels[5]={"Teal","Ochre","Burgundy","Slate","Olive"};
    parameter String skinLabels[3]={"Medium","Dark","Light"};
    parameter Integer shirtColors[5]={5737617,13345380,11231348,7769258,9015912};
    parameter Integer hairColors[6]={2696485,5323054,8673081,10310208,13612416,13223869};
    parameter Integer skinColors[3]={13142888,8542016,16773087};
    parameter Integer eyeColors[4]={8479299,10651740,7904178,9348480};
  end Wardrobe;

  model Launcher "Simulation entry points in reading order"
    parameter PlacementText placement;
    parameter Wardrobe wardrobe;
    parameter String characterTag="Character" "Catalog role for walking camera framing";
    parameter CatalogRule publicItems(catalogTag="Game", required=false);
    parameter CatalogRule playerChoices(catalogTag="Controllable", forKind="Entities",
      required=true, packageOnly=true);
    parameter Widget title(id="title", role="title", row=1, label="Rumoca Lab");
    parameter Widget mode(id="mode", role="label", row=2, label="Mode");
    parameter Widget solo(id="solo", role="choice", row=3, label="Solo");
    parameter Widget multiplayer(id="multiplayer", role="choice", row=3, label="Multiplayer");
    parameter Widget world(id="world", role="selector", choiceSource="worlds", row=4, label="World");
    parameter Widget entity(id="entity", role="selector", choiceSource="entities", row=4, label="Entity");
    parameter Widget spawn(id="spawn", role="selector", choiceSource="spawns", row=5, label="Spawn point");
    parameter Widget renderer(id="renderer", role="selector", choiceSource="renderers", row=5, label="Renderer");
    parameter Renderer three(value="three", label="Three.js", native=false);
    parameter Renderer raster(value="modelica", label="Modelica (raster)");
    parameter Renderer ray(value="ray", label="Modelica (ray tracing)");
    parameter Renderer bevy(value="bevy", label="Bevy");
    parameter Widget options(id="options", role="disclosure", row=6, label="Advanced", activeLabel="Close advanced");
    parameter Widget rooms(id="rooms", role="directory", row=7, label="Server list");
    parameter Widget start(id="start", role="primary", row=8, label="Start simulation", activeLabel="Create character", key="Enter");
    parameter Widget training(id="training", role="link", row=9, label="Training", href="ocean.html?menu=1&training=choose");
    parameter Widget hardware(id="hardware", role="action", row=10, label="Configure hardware", activeLabel="Measure again");
    parameter HardwareSetup hardwareText;
    parameter SessionStartup startup;
  end Launcher;
  annotation(Documentation(info="<html>
<p>The host supplies observations and draws the controls. Use
<a href=\"modelica://Rumoca.GUI.Chart\">Chart</a> for local distances in metres,
<a href=\"modelica://Rumoca.GUI.Inspection\">Inspection</a> for screen coordinates and
<a href=\"modelica://Rumoca.GUI.FrameRate\">FrameRate</a> to distinguish presented frames from
changes in simulation state.</p>
</html>"));
end GUI;
