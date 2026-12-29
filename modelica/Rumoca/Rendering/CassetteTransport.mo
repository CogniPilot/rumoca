within Rumoca.Rendering;
model CassetteTransport "Two cassette hubs and interlocking mechanical transport keys"
  input Real playhead(unit="s") "Actual media position, stationary during a pause or buffering";
  input Real duration(unit="s") "Length of the selected recording, zero until loaded";
  input Real running "Media transport running";
  input Real lastKey "Previous, play, next, stop or pause";
  input Real keyAge(unit="s") "Elapsed time since the last transport action";
  input Real pressed "Key still held by the operator";
  output Real supplyAngle(unit="rad");
  output Real takeUpAngle(unit="rad");
  output Real previousTravel(unit="m");
  output Real playTravel(unit="m");
  output Real nextTravel(unit="m");
  output Real stopTravel(unit="m");
  output Real pauseTravel(unit="m");
  output Real indicator;
protected
  constant Real speed(unit="m/s")=0.047625;
  constant Real hub(unit="m")=0.011;
  constant Real full(unit="m")=0.022;
  constant Real stroke(unit="m")=0.0042;
  Real progress;
  Real supplyRadius(unit="m");
  Real takeUpRadius(unit="m");
  Real momentary;
equation
  // Live streams have no reported duration. Use one side of a C60.
  progress = min(1,max(0,playhead/max(duration,1800*max(0,1-duration))));
  supplyRadius = sqrt(full^2-progress*(full^2-hub^2));
  takeUpRadius = sqrt(hub^2+progress*(full^2-hub^2));
  // Tape area grows with radius squared. Integrate speed/r analytically
  // so a seek or a slow frame cannot desynchronise the two reels.
  supplyAngle = -2*speed*playhead/(full+supplyRadius);
  takeUpAngle = -2*speed*playhead/(hub+takeUpRadius);
  momentary = min(1,max(0,(0.18-keyAge)/0.085));
  previousTravel = stroke*max(max(0,1-abs(pressed-1)),momentary*max(0,1-abs(lastKey-1)));
  playTravel = stroke*max(max(0,1-abs(pressed-2)),running);
  nextTravel = stroke*max(max(0,1-abs(pressed-3)),momentary*max(0,1-abs(lastKey-3)));
  stopTravel = stroke*max(max(0,1-abs(pressed-4)),momentary*max(0,1-abs(lastKey-4)));
  pauseTravel = stroke*max(max(0,1-abs(pressed-5)),(1-running)*max(0,1-abs(lastKey-5)));
  indicator = running;
end CassetteTransport;
