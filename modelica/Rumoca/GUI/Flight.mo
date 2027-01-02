within Rumoca.GUI;
package Flight "Flight instrument primitives in logical display coordinates"
  record Surface "Named texture bound to a mesh in the scene"
    parameter Integer displayIndex(min=0) "Stable index in the cockpit display bus";
    parameter String mesh;
    parameter Boolean transparent=false "Composite the display over the outside view";
    parameter Integer width(min=1);
    parameter Integer height(min=1);
  end Surface;

  record KeyBank "Numbered key caps, lettering, switches and warning lenses on a panel"
    parameter String keyPrefix, legendPrefix, lampPrefix;
    parameter Integer digits(min=1);
    parameter Integer keys(min=1), lamps(min=0);
    parameter Integer firstSwitch(min=1), lastSwitch(min=1);
    parameter Integer tapRadius(min=1) "Maximum pointer travel in logical pixels for a tap";
  end KeyBank;

  record PilotLabels "Compact legends on the pilot's touch controls and flight status strip"
    parameter String powerStick, controlStick, engine, park, flaps, brake;
    parameter String trim, holdBrake, braking, unloaded, leadingEdge;
  end PilotLabels;

  record CockpitLighting "Reading lamp, console flood and cassette status light"
    parameter String lampColor, floodColor "sRGB hex";
    parameter Real lampIntensity(min=0, unit="cd"), floodIntensity(min=0, unit="cd");
    parameter Real lampRange(min=0, unit="m"), floodRange(min=0, unit="m");
    parameter Real lampAngle(min=0, unit="rad") "Outer half angle";
    parameter Real lampPenumbra(min=0, max=1) "Fraction of the half angle in the soft edge";
    parameter Real tapeRed(min=0), tapeGreen(min=0), tapeBlue(min=0) "Linear emission at full intensity";
  end CockpitLighting;

  record TransportKey "A control on the cockpit audio player"
    parameter Integer transportIndex(min=0);
    parameter String mesh, hint;
  end TransportKey;

  record TapeHousing "Reels, status lamp and window that open the radio controls"
    parameter String supply, takeUp, indicator, window;
  end TapeHousing;

  record Stream "Billboards released by an aircraft presentation event"
    parameter String sourceEvent;
    parameter String also="";
    parameter Integer kind(min=0,max=7) "ParticleMotion family";
    parameter Integer count(min=1)=1;
    parameter Real intensity(min=0,max=1)=1;
    parameter Boolean ember=false "Track the live source after release";
    parameter Real seedScale=37;
  end Stream;

  record RadioCall "Arbitration for one kind of team transmission"
    parameter String eventName;
    parameter Integer precedence(min=0,max=255);
    parameter Real probability(min=0,max=1)=1;
    parameter Real lifetime(min=0,unit="s")=2.8 "Discard after this much listener time";
    parameter Real cooldown(min=0,unit="s")=3.2 "Minimum time between requests";
    parameter String gate="live" "RadioValidity output required until transmission starts";
    parameter Boolean perSeat=false "Reserve a separate attempt for each pilot";
    parameter Boolean finalReport=false "Keep this report when the result is announced";
  end RadioCall;

  record Formation "Shared team flight controls and status labels"
    parameter String title, armament, edit, add, remove, start, practice, contest;
    parameter String team, spawn, pilot, owner, automatic, inherit;
    parameter String firstTeam, secondTeam, firstCallsign, secondCallsign;
    parameter String firstWin, secondWin, draw, rematch, resetting;
    parameter String follow, following, lost, names, namesHint, namesLabel, namesKey;
    parameter String outOfRange, unknownSeat, occupied, inbound, out;
    parameter Real noticeTime(min=0,unit="s"), radioGain(min=0,max=1);
  end Formation;

  record Training "Tracking task offered by the training panel"
    parameter String id, label, summary, plant;
    parameter String world, entity, spawn, pilot, controller;
    parameter Real dt(min=1e-6,unit="s");
    parameter Integer ticksPerDecision(min=1), decisionsPerRollout(min=1), maxCpuLanes(min=1);
    parameter Integer actions(min=1), features(min=1);
  end Training;

  record PolicyAction "Row of a controller checkpoint"
    parameter Integer actionIndex(min=1);
    parameter String label;
  end PolicyAction;

  record PolicyFeature "Column of a controller checkpoint"
    parameter Integer featureIndex(min=1);
    parameter String label;
  end PolicyFeature;

  record Scale "Scrolling tape with a boxed value and optional reference"
    parameter String signal;
    parameter String caption;
    parameter Boolean left "Draw ticks to the left of the axis";
    parameter Boolean unsigned "Suppress negative marks";
    parameter Real numerator=1 "Display units per input unit, numerator";
    parameter Real denominator(min=1e-12)=1;
    parameter Real step(min=1e-12) "Distance between marks in display units";
    parameter Real spacing(min=1) "Logical pixels per step";
    parameter Real x, y "Centre of the axis";
    parameter Real width(min=1), height(min=1) "Reference window";
    parameter Real title "Vertical centre of the caption";
    parameter Real tick(min=0);
    parameter Real size(min=1);
    parameter Integer count(min=1) "Ticks on each side";
  end Scale;

  record StripStyle "Tick and reference geometry shared by the vertical strips"
    parameter Real stroke, labelOffset, labelSize, labelClearance, inset;
    parameter Real reducedSize, reduceAt, titleSize;
    parameter Real margin, arrowWidth, arrowHeight, arrowStroke;
  end StripStyle;

  record Heading "Wrapping course strip in degrees"
    parameter String signal;
    parameter Real x, y "Origin on the baseline";
    parameter Real step(min=1);
    parameter Real spacing(min=1) "Logical pixels per degree";
    parameter Integer count(min=1);
    parameter Real width(min=1), height(min=1) "Heading window";
    parameter Real size(min=1);
    parameter Real majorStep, majorHeight, minorHeight, stroke, labelOffset, labelSize;
    parameter Real boxOffset, margin, arrowWidth, arrowHeight, arrowStroke;
  end Heading;

  record Ladder "Pitch marks on the horizon plane"
    parameter String pitch, bank, horizon, spacing;
    parameter Real x, y "Level flight centre";
    parameter Integer left, top, right, bottom "Clipping rectangle";
    parameter Real aspect(min=1e-12) "Physical width per logical unit over physical height";
    parameter Real step(min=1);
    parameter Real gap(min=0) "Clear radius at the flight axis";
    parameter Real span(min=1) "Radius of each pitch line";
    parameter Real extent(min=1) "Radius of the horizon";
    parameter Real label "Horizontal offset of pitch numerals";
    parameter Real size(min=1);
    parameter Integer count(min=1);
    parameter Real stroke, hook, hookStroke;
    parameter Integer dashes(min=1);
    parameter Real extra, duty(min=0,max=1);
  end Ladder;

  record FlightPath "Flight path symbol on normalized coordinates"
    parameter String horizontal, vertical, speed;
    parameter Real minimum "Hide below this airspeed";
    parameter Real radius(min=1), wing(min=1), fin(min=1);
    parameter Real stroke;
  end FlightPath;

  record Approach "Optional course and glideslope bars"
    parameter String lateral, vertical;
    parameter String localizer, glide;
    parameter String active, idle "Mode captions";
    parameter Real x, y "Centre of the guidance scale";
    parameter Real horizontal, downward "Logical units for a full-scale reading";
    parameter Real span "Half length of a bar";
    parameter Real labelx, labely, size;
    parameter Real stroke;
  end Approach;

  record Legend "Text beside an optional scaled readout"
    parameter String signal="" "Leave empty for a fixed caption";
    parameter String visible="" "Optional positive visibility signal";
    parameter String prefix="", suffix="";
    parameter Real divisor(min=1e-12)=1;
    parameter Boolean unsigned=false;
    parameter Integer places(min=0,max=6)=0;
    parameter Real x, y, size;
  end Legend;

  record Warning "Cautions in descending priority order on one line"
    parameter String signal;
    parameter String caption;
    parameter Integer priority(min=1,max=16);
    parameter Boolean retrigger=false "Rearm an acknowledged warning on a new event";
  end Warning;

  record Status "Status line shared by cautions and the optional game"
    parameter Real x, y, size;
    parameter String incoming, count, rounds, lock;
    parameter String warning, empty, selected, acquiring, ready;
    parameter String primary, secondary "Count suffixes";
    parameter Real alertSize;
  end Status;

  record Button "A panel control or one position reused on both display bezels"
    parameter Integer position(min=1);
    parameter String label "Button description";
    parameter String caption="", activeCaption="" "Soft key legends";
    parameter String action "Panel command";
    parameter String target="", alternate="" "Command arguments";
    parameter String signal="" "Optional indicator for a simulation command";
    parameter String keyCode="" "Optional keyboard shortcut for the same panel action";
    parameter Boolean withShift=false;
    parameter Boolean inverted=false;
    parameter Boolean indicator=true;
  end Button;

  record Lens "Caution light above the panel"
    parameter Integer lensIndex(min=0);
    parameter Boolean master=false "Shows any unacknowledged caution";
    parameter String first="", second="", third="" "Light for any positive source";
  end Lens;

  record PageStep "One selectable multifunction page in cycling order"
    parameter Integer sequence(min=1);
    parameter String page;
    parameter Boolean game=false "Available only in an armed simulation";
    parameter Integer highlight(min=0)=0 "Illuminated legend, zero for none";
  end PageStep;

  record EntryPage "Data page, navigation and numeric field policy"
    parameter String entryId;
    parameter Integer sequence(min=0)=0 "Zero omits the page from the sequence key";
    parameter Integer shortcut(min=0,max=9)=0 "Zero omits the page from the list";
    parameter String caption="", hint="", prefix="";
    parameter Integer digits(min=0,max=9)=0 "Zero denotes a read-only page";
    parameter Integer minimum(min=0)=0, maximum(min=0)=0;
    parameter Integer period(min=0)=0 "Nonzero for circular values";
    parameter Boolean fixedOctal=false;
    parameter String submit="" "Command on enter in a read-only page";
  end EntryPage;

  record Deck "Start pages, controls and optional game overrides"
    parameter Integer bezelCount(min=1) "Keys around each multifunction display";
    parameter String left, right, gamePage, returnPage;
    parameter String gameSignal, teamSignal;
    parameter String home, listPage, inputPage;
    parameter Integer editorCapacity(min=1,max=9), step(min=1);
    parameter Integer initialChannel(min=1), initialCode(min=0);
    parameter Real adjustment(min=0.001,max=1) "Brightness or gain increment";
    parameter Real backlight(min=0,max=1), consoleBase, consoleDimmer, consoleFlood;
  end Deck;

  record RangeStep "Selectable chart radius in nautical miles"
    parameter Integer rangeIndex(min=1);
    parameter Real radius(min=0.001);
    parameter Real limit(min=0)=0 "Automatic selection below this distance in metres. Zero for manual only";
  end RangeStep;

  record Number "Format one scalar in aviation or metric units"
    parameter String signal;
    parameter Real factor=1, divisor(min=1e-12)=1;
    parameter String suffix="";
    parameter Integer places(min=0,max=6)=0;
    parameter Integer padding(min=0,max=12)=0;
    parameter Boolean zeroPad=false, signed=false;
    parameter Integer modulo(min=0)=0 "Wrap after rounding, for example a heading";
    parameter Boolean convertible=false;
    parameter Real metricFactor=1, metricDivisor(min=1e-12)=1;
    parameter String metricSuffix="";
    parameter Integer metricPlaces(min=0,max=6)=0;
  end Number;

  record State "Caption below, within or above an interval"
    parameter String signal;
    parameter Real lower, upper;
    parameter String low, middle, high;
  end State;

  record Row "One line of text with up to two formatted fields"
    parameter String onPage "The display page or data entry page";
    parameter Boolean dataPage=false;
    parameter Real x, y, size(min=1);
    parameter String caption="", first="", separator="", second="", suffix="";
    parameter String pen="Green";
    parameter String visible="Always";
  end Row;

  record EntryLayout "Editable readout, scratchpad and hint"
    parameter Integer background(min=0,max=16777215);
    parameter Real x, y, spacing, size, fit;
    parameter String missing, invalid, before, after;
  end EntryLayout;

  record Console "One column of side panel indicators"
    parameter Integer firstButton(min=1);
    parameter Real label, knob, top, spacing;
    parameter Real radius, weight, captionOffset, valueOffset, captionSize, valueSize;
    parameter Integer separatorX, separatorWidth, separatorHeight;
    parameter String enabled, disabled;
  end Console;

  record PanelInks "Instrument palette in sRGB"
    parameter Integer normal, bright, dim, accent, caution, console, separator;
  end PanelInks;

  record Bezel "Clockwise labels around a rectangular display"
    parameter Real start, spacing, insetX, insetY, size;
    parameter Integer advance, padding, height;
    parameter Integer background, opacity;
  end Bezel;

  record TestPattern "Stepped luminance and circular alignment reference"
    parameter Integer bars(min=1), increment, top, height;
    parameter Real x, y, radius, weight, size;
    parameter String caption;
  end TestPattern;

  record Camera "Viewport and reticle on the camera input"
    parameter Real x, y, radius, weight, gap, arm, stroke;
    parameter Real fov, forward, depression, nearPlane, farPlane;
    parameter Integer pixels, periodMs, slowPeriodMs;
  end Camera;

  record Attitude "Pitch ladder and stationary aircraft reference"
    parameter String bank, pitch;
    parameter Real x, y, limit, scale;
    parameter Integer left, top, right, bottom, marks, step;
    parameter Real horizon, tick, weight, label, size;
    parameter Real gap, span, stroke, radius;
  end Attitude;

  record CompassRose "Chart overlay and traffic limits"
    parameter String heading, north;
    parameter Real x, y, radius, nearRing, farRing, weight;
    parameter Integer ringColor, opacity;
    parameter Real course, line, label, size;
    parameter Real angle, wing, nose, tail, stroke;
    parameter Real clipX, clipY;
  end CompassRose;

  record Deviation "Crossed bars with flags when approach guidance is unavailable"
    parameter String caption, course, lateral, vertical, localizer, glide, locFlag, gsFlag;
    parameter Real x, y, top, title, radius, weight, dot, spacing, span, stroke;
    parameter Integer count(min=1);
    parameter Real locX, gsX, flagY, flagSize;
  end Deviation;

  record VisorLayout "Head-relative flight references in logical screen pixels"
    parameter Real crossRadius(min=0), lineWidth(min=0.1);
    parameter Real outlineWidth(min=0), outlineOpacity(min=0,max=1);
    parameter Real maxWidthFraction(min=0.01,max=1);
    parameter Real tapeBelow(min=0), tapeFraction(min=0,max=0.5);
    parameter Real tapeSpan(min=1) "Degrees over the full width";
    parameter Integer tapeExtent(min=1,max=180), tickStep(min=1), majorStep(min=1);
    parameter Real majorHeight(min=1);
    parameter Real speedFactor(min=0), speedDivisor(min=1e-12), altitudeDivisor(min=1e-12);
    parameter Integer outline(min=0,max=16777215);
  end VisorLayout;

  record Sight "Simulation contact shapes, sized relative to the traffic marker"
    parameter Real selectedRadius(min=0), otherRadius(min=0);
    parameter Real lineWidth(min=0.1), selectedWidth(min=0.1);
    parameter Real edgeInset(min=0), pointerLength(min=1), pointerHeight(min=1);
    parameter Real corner(min=0,max=1), arm(min=0,max=1), ring(min=0,max=1);
    parameter String lockCaption;
    parameter Integer outline(min=0,max=16777215);
  end Sight;

  record Inventory "Optional game status and station row"
    parameter String name, count, rack, lock, incoming, tracked;
    parameter String empty, ready, acquiring, selected, warning, caution;
    parameter Real x, y, size, alertY, alertSize;
    parameter Real start, spacing, baseline, scale;
    parameter Integer unloaded;
    parameter Real separator, halfWidth;
  end Inventory;

  record Station "One bit of the simulation inventory"
    parameter Integer stationIndex(min=1), bit(min=0,max=31);
  end Station;

  record Meter "Horizontal condition bar"
    parameter String signal, caption;
    parameter Integer meterX, meterY;
    parameter Integer rosterIndex(min=0)=0 "Component position in the roster, zero for a summary";
    parameter String rosterLabel="";
  end Meter;

  record MeterStyle "Condition bar dimensions and normal reading"
    parameter Integer width(min=1), height(min=1), offset, background;
    parameter Real size(min=1), full(min=0.001);
  end MeterStyle;
  annotation(Documentation(info="<html>
<p>Bind a display to a mesh with <a href=\"modelica://Rumoca.GUI.Flight.Surface\">Surface</a>
and give it positive pixel dimensions. The bus index starts at zero. For key input,
<code>tapRadius</code> measures allowed pointer travel in logical pixels.</p>
</html>"));
end Flight;
