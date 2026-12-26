within Rumoca;
package GUI "Shared host actions for simulation viewers"
  record Action "A host command, independent of the input device and renderer"
    parameter String id "Stable action identifier";
    parameter String label;
    parameter String key="" "Optional keyboard code";
    parameter String activeLabel="" "Label when a toggle is active";
  end Action;

  record Control "A host input bound to one scalar scenario command"
    extends Action;
    parameter String gesture="toggle" "toggle, axis, ramp, hold, count or trim";
    parameter String negativeKey="" "Key for decreasing or negative motion";
    parameter String alternate="" "Second binding for the positive key";
    parameter String negativeAlternate="";
    parameter String latch="" "Optional toggle that holds this command";
    parameter String requiresInput="" "Reset when this input is off";
    parameter String inhibitedBy="" "Reset when this input is on";
    parameter String displayUnit="1" "deg for angular input in radians";
    parameter Real gain=1 "Axis magnitude, ramp rate or trim increment";
    parameter Real limit=1 "Upper magnitude for cumulative controls";
    parameter Real neutral=0 "Rest or initial value in display units";
    parameter Boolean optional=false "Hide when this scenario omits the command input";
    parameter Boolean parked=false "Active for a parked start";
  end Control;

  record Readout "A scalar on a committed frame"
    parameter String outputName;
    parameter String label;
    parameter String displayUnit="";
    parameter Real factor=1;
    parameter Integer precision=0;
    parameter Real respawnDelay(unit="s")=0 "For an event timestamp, reset after this delay. Negative timestamps mean no event";
  end Readout;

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
    parameter String requiresService="" "Only offer controls the selected scenario can supply";
    parameter String choiceSource="" "Optional host list for selectors whose options depend on the session";
    parameter String initialValue="" "Initial selection or true for an enabled toggle";
    parameter String shortcut="" "Short label when pinned to the toolbar";
    parameter Boolean pinned=false "Pin by default";
  end Widget;

  record Choice "Value delivered to the host when a menu item is selected"
    parameter String owner "Widget identifier";
    parameter String value;
    parameter String label;
  end Choice;

  record ChartLayer "North-up image bounds in world coordinates, in metres"
    parameter String world "Qualified Modelica world";
    parameter String file="chart.png" "Relative to the world's visualization assets";
    parameter Boolean bathymetry=false "Tint depths below zero on survey images";
    parameter Integer span(min=1)=30 "Minimum width in metres at the default zoom";
    parameter Integer west;
    parameter Integer south;
    parameter Integer east;
    parameter Integer north;
  end ChartLayer;

  record MapStyle "Common sizing in logical pixels"
    parameter Integer width(min=1)=304;
    parameter Integer height(min=1)=200;
    parameter Integer inset(min=0)=16;
    parameter Integer markerSize(min=1)=18;
    parameter Integer positionSize(min=1)=10;
    parameter String water="234957";
    parameter String position="ffbf5e";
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

  record PerformanceTimeline "Work, wall-clock intervals and missed deadlines"
    parameter Integer width(min=1)=490;
    parameter Integer targetHz(min=1)=60;
    parameter Integer initialMs(min=0)=2000;
    parameter String bars="Timing bars";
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
  end PerformanceTimeline;

  record SessionLayout "Logical pixels at the host text scale"
    parameter Integer headingWidth(min=240)=404;
    parameter Integer dockWidth(min=240)=432;
    parameter Integer margin(min=0)=16;
    parameter Integer dockHeight(min=32)=52;
    parameter Integer panelInset(min=0)=12;
    parameter Integer tabHeight(min=32)=38;
    parameter Integer tabGap(min=0)=3;
    parameter Integer minMapHeight(min=240)=400;
    parameter Integer minTimelineHeight(min=240)=420;
  end SessionLayout;

  model Default "Shared session layout. Hosts bind supported actions to their own devices."
    parameter SessionLayout layout;
    parameter PerformanceTimeline profile;
    parameter Widget controls(id="controls", label="Controls", role="tab", row=1, key="KeyH");
    parameter Widget instruments(id="instruments", label="Instruments", role="tab", row=2);
    parameter Widget settings(id="settings", label="Settings", role="tab", row=3);
    parameter Widget menu(id="menu", label="Menu", role="tab", row=4);

    parameter Widget minimize(id="minimize", label="Collapse", activeLabel="Expand", role="toggle", section="header", row=1);
    parameter Widget close(id="close", label="Close", role="button", section="header", row=2);
    parameter Widget back(id="back", label="Back", role="button", section="header", row=3);

    parameter Widget keyboard(id="keyboard", label="Keyboard shortcuts", role="group", section="controls", row=1);
    parameter Widget sticks(id="sticks", label="Show control inputs", role="toggle", section="controls", row=2, requiresService="commands");

    parameter Widget timeline(id="timeline", label="Performance timeline", role="toggle", section="instruments", row=1, shortcut="Timing");
    parameter Widget compass(id="compass", label="Compass", role="toggle", section="instruments", row=2, shortcut="Compass", requiresService="pose");
    parameter Widget map(id="map", label="Map and spawn points", role="toggle", section="instruments", row=3, shortcut="Map", pinned=true, requiresService="map");
    parameter Widget telemetry(id="telemetry", label="Detailed telemetry", role="toggle", section="instruments", row=4);
    parameter Widget stats(id="stats", label="Frame rate and simulation speed", role="toggle", section="instruments", row=5);
    parameter Widget shortcuts(id="shortcuts", label="Toolbar shortcuts", role="group", section="instruments", row=6);
    parameter Widget defaults(id="defaults", label="Restore defaults", role="button", section="instruments", row=7);
    parameter Widget freeze(id="freeze", label="Freeze", activeLabel="Resume", role="toggle", section="timeline", row=1);
    parameter Widget clear(id="clear", label="Clear", role="button", section="timeline", row=2);

    parameter Widget view(id="view", label="Camera and diagnostics", role="group", section="settings", row=1);
    parameter Widget graphics(id="graphics", label="Graphics and performance", role="group", section="settings", row=2);
    parameter Widget environment(id="environment", label="Environment", role="group", section="settings", row=3);
    parameter Widget audio(id="audio", label="Audio", role="group", section="settings", row=4, requiresService="audio");
    parameter Widget cycleCamera(id="cycleCamera", label="Switch camera", role="button", section="view", row=1, key="KeyV", shortcut="View");
    parameter Widget resetCamera(id="resetCamera", label="Reset camera", role="button", section="view", row=2);
    parameter Widget physics(id="physics", label="Body axes", role="toggle", section="view", row=3, requiresService="pose");
    parameter Widget renderer(id="renderer", label="Renderer", role="selector", section="graphics", row=1, key="F6", choiceSource="renderers");
    parameter Widget quality(id="quality", label="Graphics quality", role="selector", section="graphics", row=2, initialValue="balanced");
    parameter Widget speed(id="speed", label="Simulation speed", role="selector", section="graphics", row=3, initialValue="1", requiresService="session");
    parameter Widget sky(id="sky", label="Time of day", role="selector", section="environment", row=1, initialValue="day");
    parameter Widget wind(id="wind", label="Surface wind", role="selector", section="environment", row=2, initialValue="5", requiresService="water");
    parameter Widget sound(id="sound", label="Sound effects", role="toggle", section="audio", row=1, shortcut="Sound", requiresService="audio");
    parameter Widget volume(id="volume", label="Effects volume", role="selector", section="audio", row=2, initialValue="50", requiresService="audio");
    parameter Widget radio(id="radio", label="Radio", role="toggle", section="audio", row=3, shortcut="Radio", requiresService="radio");

    parameter Widget pause(id="pause", label="Pause", activeLabel="Resume", role="toggle", section="menu", row=1, key="KeyP", shortcut="Pause", pinned=true, requiresService="session");
    parameter Widget respawn(id="respawn", label="Respawn", role="button", section="menu", row=2, key="Home", shortcut="Respawn", requiresService="session");
    parameter Widget spawn(id="spawn", label="Change spawn point", role="group", section="menu", row=3, requiresService="map");
    parameter Widget training(id="training", label="Training", role="link", section="menu", row=4, href="ocean.html?menu=1&training=choose");
    parameter Widget mainMenu(id="mainMenu", label="Main menu", role="button", section="menu", row=5, key="Escape", shortcut="Menu");

    parameter Choice low(owner="quality", value="low", label="Low");
    parameter Choice balanced(owner="quality", value="balanced", label="Balanced");
    parameter Choice high(owner="quality", value="high", label="High");

    parameter Choice realTime(owner="speed", value="1", label="Real time");
    parameter Choice speed15(owner="speed", value="1.5", label="1.5x");
    parameter Choice speed2(owner="speed", value="2", label="2x");
    parameter Choice speed4(owner="speed", value="4", label="4x");
    parameter Choice speed8(owner="speed", value="8", label="8x");
    parameter Choice speed10(owner="speed", value="10", label="10x");
    parameter Choice speed16(owner="speed", value="16", label="16x");
    parameter Choice speed20(owner="speed", value="20", label="20x");
    parameter Choice slow(owner="speed", value="0.5", label="Half speed");
    parameter Choice slowMotion(owner="speed", value="0.1", label="1/10 speed");
    parameter Choice inspectMotion(owner="speed", value="0.01", label="1/100 speed");

    parameter Choice day(owner="sky", value="day", label="Day");
    parameter Choice sunset(owner="sky", value="sunset", label="Sunset");
    parameter Choice moon(owner="sky", value="moonlit", label="Moonlit");
    parameter Choice night(owner="sky", value="night", label="Night");
    parameter Choice cycle(owner="sky", value="cycle", label="Day and night");
    parameter Choice calm(owner="wind", value="0", label="Calm");
    parameter Choice breeze(owner="wind", value="5", label="5 m/s");
    parameter Choice fresh(owner="wind", value="9", label="9 m/s");
    parameter Choice strong(owner="wind", value="12", label="12 m/s");

    parameter Choice quiet(owner="volume", value="10", label="10%");
    parameter Choice soft(owner="volume", value="25", label="25%");
    parameter Choice normal(owner="volume", value="50", label="50%");
    parameter Choice loud(owner="volume", value="75", label="75%");
    parameter Choice fullVolume(owner="volume", value="100", label="100%");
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

  model DisplayOptions "Local display preferences with a reversible preview"
    parameter Dialog display(id="display", label="Display options", row=1);
    parameter Widget palette(id="theme", label="Theme", role="selector", section="display", row=1, initialValue="ocean");
    parameter Theme ocean(value="ocean", label="Ocean", canvas="#081C28", panel="#102D3C", field="#183D50", line="#355668", text="#F0F9FF", muted="#AEC7D5", accent="#7EE1CC", onAccent="#07292B", highlight="#FFB454");
    parameter Theme daylight(value="daylight", label="Daylight", canvas="#DCE8EF", panel="#FFFFFF", field="#ECF2F7", line="#B8CBD8", text="#102834", muted="#445E70", accent="#006C66", onAccent="#FFFFFF", highlight="#BA5200");
    parameter Theme contrast(value="contrast", label="Contrast", canvas="#030405", panel="#091017", field="#19202B", line="#A2AEBC", text="#FFFFFF", muted="#E3EAF1", accent="#FFE05C", onAccent="#171202", highlight="#64DDFB");
    parameter Widget scale(id="scale", label="Text size", role="selector", section="display", row=2, initialValue="100");
    parameter Choice regular(owner="scale", value="100", label="100%");
    parameter Choice large(owner="scale", value="125", label="125%");
    parameter Choice largest(owner="scale", value="150", label="150%");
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

  model Launcher "Simulation entry points in reading order"
    parameter Widget title(id="title", role="title", row=1, label="Rumoca Sim");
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
  end Launcher;
end GUI;
