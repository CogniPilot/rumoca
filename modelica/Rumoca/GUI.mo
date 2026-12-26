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

  record Widget "A named control in a section of the host interface"
    extends Action;
    parameter String section="" "Container identifier, empty at the root";
    parameter String role "Presentation and interaction kind";
    parameter Integer row(min=1);
    parameter String href="" "Destination relative to the simulation site";
  end Widget;

  model Default "Shared session layout. Hosts bind supported actions to their own devices."
    parameter Widget controls(id="controls", label="Controls", role="tab", row=1, key="KeyH");
    parameter Widget instruments(id="instruments", label="Instruments", role="tab", row=2);
    parameter Widget settings(id="settings", label="Settings", role="tab", row=3);
    parameter Widget menu(id="menu", label="Menu", role="tab", row=4);

    parameter Widget minimize(id="minimize", label="Collapse", activeLabel="Expand", role="toggle", section="header", row=1);
    parameter Widget close(id="close", label="Close", role="button", section="header", row=2);

    parameter Widget telemetry(id="telemetry", label="Detailed telemetry", role="toggle", section="instruments", row=1);
    parameter Widget stats(id="stats", label="Frame rate and simulation speed", role="toggle", section="instruments", row=2);
    parameter Widget timeline(id="timeline", label="Performance timeline", role="toggle", section="instruments", row=3);
    parameter Widget freeze(id="freeze", label="Freeze", activeLabel="Resume", role="toggle", section="timeline", row=1);
    parameter Widget clear(id="clear", label="Clear", role="button", section="timeline", row=2);

    parameter Widget renderer(id="renderer", label="Renderer", role="selector", section="settings", row=1, key="F6");
    parameter Widget camera(id="cycleCamera", label="Switch camera", role="button", section="settings", row=2, key="KeyV");
    parameter Widget resetCamera(id="resetCamera", label="Reset camera", role="button", section="settings", row=3);
    parameter Widget defaults(id="defaults", label="Restore defaults", role="button", section="settings", row=4);

    parameter Widget pause(id="pause", label="Pause", activeLabel="Resume", role="toggle", section="menu", row=1, key="KeyP");
    parameter Widget respawn(id="respawn", label="Respawn", role="button", section="menu", row=2, key="Home");
    parameter Widget training(id="training", label="Training", role="link", section="menu", row=3, href="ocean.html?menu=1&training=choose");
    parameter Widget mainMenu(id="mainMenu", label="Main menu", role="button", section="menu", row=4, key="Escape");
  end Default;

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
    parameter Widget world(id="world", role="selector", row=4, label="World");
    parameter Widget entity(id="entity", role="selector", row=4, label="Entity");
    parameter Widget spawn(id="spawn", role="selector", row=5, label="Spawn point");
    parameter Widget renderer(id="renderer", role="selector", row=5, label="Renderer");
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
