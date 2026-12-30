within Rumoca;
package Audio "Sound driven by committed simulation observations"
  record Emitter "Sound or voice connected to an entity observation"
    parameter String clip "An audio/ file in the entity or a modelica:// URI in the pack’s Resources/Audio/Effects directory";
    parameter String drive "Observation used for pitch and gain";
    parameter String gate="" "If set, play only while this observation is positive";
    parameter String muteAfter="" "Silence while this event timestamp is nonnegative";
    parameter String mode="loop" "loop follows the drive, once plays on counter or timestamp increase, rising plays on a transition from nonpositive to positive";
    parameter Boolean voice=false "Play centrally on the independently switchable voice channel";
    parameter Real curve[:,3] "Rows of absolute observation, playback rate and linear gain";
    parameter Boolean propagate=false "Use finite-speed propagation and pressure attenuation for exterior listeners";
    parameter Real referenceDistance(unit="m",min=0)=10 "Falloff scale in metres";
    parameter Real maxDistance(unit="m",min=0)=120 "Hearing range";
    parameter Real attack(unit="s", min=0)=0 "Loop fade-in when its gate opens";
    parameter Real cabinRadius(unit="m", min=0)=0 "Full interior mix to this listener distance, fading to exterior at twice this distance";
    parameter Real cabinGain(min=0)=1 "Interior volume multiplier";
    parameter Real cabinCutoff(unit="Hz", min=0)=0 "Interior low-pass frequency, zero disables";
    parameter String cabinOpen="" "Observation in 0..1 for canopy or door opening";
    parameter Real bandpass(unit="Hz",min=0)=0 "Filter centre frequency, zero for full range";
  end Emitter;

  model CueGate "Interpret an emitter's committed observation and its optional guards"
    input Real reading, gate, muteAfter, enabled;
    input Real once, rising;
    output Real magnitude, gateOpen, trigger, audible;
  equation
    magnitude = abs(reading);
    gateOpen = if noEvent(gate > 0) then 1 else 0;
    // A positive level is event one. A counter can then signal later events without going low.
    trigger = if noEvent(rising > 0) then
      (if noEvent(reading > 0) then max(1, noEvent(floor(reading))) else 0) else reading;
    audible = if noEvent(enabled > 0 and gateOpen > 0 and muteAfter < 0 and
      (once <= 0 or reading >= 0) and (rising <= 0 or trigger > 0)) then 1 else 0;
  end CueGate;

  model CueCurve "Interpolate the two rows bracketing the absolute drive, including a single-row cue"
    input Real magnitude, lower, lowerRate, lowerGain, upper, upperRate, upperGain;
    output Real speed, volume;
  protected
    Real fraction;
  equation
    fraction = if noEvent(upper > lower) then min(1, max(0, (magnitude-lower)/(upper-lower))) else 0;
    speed = lowerRate + fraction*(upperRate-lowerRate);
    volume = lowerGain + fraction*(upperGain-lowerGain);
  end CueCurve;

  model CueTransition "Suppress an already active rising cue on attach and rearm after resets"
    input Real trigger, previous, observed, rising, gateOpen, wasClosed;
    output Real fire, opened;
  equation
    fire = if noEvent((rising <= 0 or observed > 0) and trigger >= 0 and trigger > previous)
      then 1 else 0;
    opened = if noEvent(gateOpen > 0 and wasClosed > 0) then 1 else 0;
  end CueTransition;

  model ListenerProjection "Project source displacement on the listener's right axis"
    input Real dx, dy, dz, rightX, rightY, rightZ;
    output Real distance, balance;
  equation
    distance = sqrt(dx*dx + dy*dy + dz*dz);
    balance = (dx*rightX + dy*rightY + dz*rightZ)/max(2, distance);
  end ListenerProjection;

  model LandscapeCell "Listener coordinates in a north-up sound map with a zero-based host buffer"
    input Real x, z, width, side;
    output Real first, second, third, fourth, u, v;
  protected
    Real column, row, i, j;
  equation
    column = min(side-1,max(0,(0.5+x/width)*(side-1)));
    row = min(side-1,max(0,(0.5+z/width)*(side-1)));
    i = min(side-2,noEvent(floor(column)));
    j = min(side-2,noEvent(floor(row)));
    first = j*side+i;
    second = first+1;
    third = first+side;
    fourth = third+1;
    u = column-i;
    v = row-j;
  end LandscapeCell;

  model LandscapeMix "Fade from garden or street ambience to open air with height above local ground"
    input Real altitude, u, v;
    input Real ground1, ground2, ground3, ground4;
    input Real urban1, urban2, urban3, urban4;
    input Real sunUp "Vertical component of the unit solar direction";
    input Real windEast, windNorth "Local horizontal wind including gusts in m/s";
    output Real outdoor, city, wind, crickets, gale;
  protected
    Real ground, urban, height, climb, exposure, twilight, day, speed, blend, strong, air;
  equation
    ground = (1-v)*((1-u)*ground1+u*ground2)+v*((1-u)*ground3+u*ground4);
    urban = min(1,max(0,(1-v)*((1-u)*urban1+u*urban2)+v*((1-u)*urban3+u*urban4)));
    height = max(0,altitude-ground);
    climb = min(1,max(0,(height-4)/80));
    exposure = climb*climb*(3-2*climb);
    twilight = min(1,max(0,(sunUp+0.10)/0.18));
    day = twilight*twilight*(3-2*twilight);
    outdoor = 0.34*sqrt(1-urban)*(1-exposure)^2*sqrt(day);
    crickets = 0.25*(1-urban)^2*(1-exposure)^2*sqrt(1-day);
    city = 0.31*sqrt(urban)*(1-exposure);
    speed = sqrt(windEast^2+windNorth^2);
    blend = max(0,min(1,(speed-4)/12));
    strong = blend^2*(3-2*blend);
    air = 0.025+0.30*exposure+0.19*min(1,speed/16);
    wind = air*sqrt(1-strong);
    gale = air*sqrt(strong);
  end LandscapeMix;

  model CueMix "Pressure or intensity falloff, cabin, gate attack and underwater filtering"
    input Real distance, balance, referenceDistance, maxDistance, propagate;
    input Real cabinRadius, cabinGain, cabinCutoff, opening;
    input Real elapsed, attack, level, rate, bandpass, submerged;
    output Real audible, gain, pan, speed, frequency, cabin;
  protected
    Real inside, ceiling, cutoff, filtered, wet, envelope, volume, squared, taper, pressure, intensity, attenuation;
  equation
    inside = if noEvent(cabinRadius > 0) then min(1, max(0, 2-distance/cabinRadius)) else 0;
    cabin = inside*(1-min(1, max(0, opening)));
    pan = min(1, max(-1, balance*(1-inside)));
    wet = min(1, max(0, submerged));
    envelope = if noEvent(attack > 0 and elapsed >= 0) then min(1, elapsed/attack) else 1;
    volume = min(1, max(0, level*envelope*(1+cabin*(cabinGain-1))));
    audible = if noEvent(volume > 0 and distance <= maxDistance) then 1 else 0;
    squared = 1+(distance/max(0.000001, referenceDistance))^2;
    taper = min(1, max(0, 4*(1-distance/max(0.000001, maxDistance))));
    pressure = taper/sqrt(squared);
    intensity = 1/squared;
    attenuation = if noEvent(propagate > 0) then pressure else intensity;
    gain = audible*volume*attenuation*(1-0.75*wet);
    speed = min(4, max(0.05, rate));
    ceiling = if noEvent(cabinCutoff > 0) then cabinCutoff else 18000;
    cutoff = 18000*(ceiling/18000)^cabin;
    filtered = if noEvent(bandpass > 0) then bandpass else cutoff;
    frequency = filtered*(1-0.68*wet);
  end CueMix;

  model CueEnvelope "Emitter scheduling, parameter slew and voice priority on the effects bus"
    input Real slot, ducked;
    output Real phase, speechGap, releaseTime, retireAfter, updatePeriod;
    output Real rateTime, filterTime, loopTime, eventTime, panTime, masterTime;
    output Real duckGain, duckTime, filterQ, fullBand;
  equation
    phase = 0.17*slot-noEvent(floor(0.17*slot));
    speechGap = 0.22;
    releaseTime = 0.065;
    retireAfter = 0.5;
    updatePeriod = 0.032;
    rateTime = 0.045;
    filterTime = 0.08;
    loopTime = 0.04;
    eventTime = 0.003;
    panTime = 0.07;
    masterTime = 0.012;
    duckGain = if noEvent(ducked > 0) then 0.2 else 1;
    duckTime = if noEvent(ducked > 0) then 0.035 else 0.22;
    filterQ = 0.65;
    fullBand = 18000;
  end CueEnvelope;

  model RadioPitch "Resample an excited call with a short upward pitch sweep"
    input Real position, left, right;
    output Real value, advance;
  protected
    Real phase, rise;
  equation
    phase = min(1, position/(24000*0.78));
    rise = sin(3.141592653589793*phase);
    value = left + (right - left)*(position - noEvent(floor(position)));
    advance = 1 + 0.105*rise^2;
  end RadioPitch;

  model RadioWindow "24 kHz speech bounds and padding in whole 10 ms cue units"
    input Real samples, first, pastLast;
    output Real startIndex, endIndex, frames, padding, minimum, maximum;
    output Real threshold;
  equation
    threshold = 0.012;
    startIndex = max(0, first - 720);
    endIndex = min(samples, pastLast + 1350);
    minimum = 24000*0.22;
    maximum = 24000*5;
    padding = 960;
    frames = 240*noEvent(ceil((endIndex - startIndex + 2*padding)/240));
  end RadioWindow;

  model RadioReceiver "One handset sample with band limiting, receiver noise and cue fade"
    input Real index, frames, rms, raw;
    input Real seed, hiss, dc, low, filtered;
    output Real nextSeed, nextHiss, nextDc, nextLow, nextFiltered, value;
  protected
    Real randomWord, noise, signalLevel, edgeDistance, fade, level;
  equation
    // This integer recurrence and its unwrapped product are exact in binary64.
    randomWord = seed*1664525 + 1013904223;
    nextSeed = randomWord - 4294967296*noEvent(floor(randomWord/4294967296));
    noise = nextSeed/2147483648 - 1;
    nextHiss = hiss + 0.43*(noise - hiss);
    signalLevel = raw*(0.19/max(0.001, rms));
    nextDc = dc + 0.081*(signalLevel - dc);
    nextLow = low + 0.59*(signalLevel - nextDc - low);
    nextFiltered = filtered + 0.60*(nextLow - filtered);
    edgeDistance = min(index - 240, frames - index - 240);
    fade = max(0, min(1, edgeDistance/960));
    level = fade*fade*(3 - 2*fade);
    value = level*(0.78*tanh(2.55*nextFiltered) + 0.051*(noise - nextHiss));
  end RadioReceiver;
end Audio;
