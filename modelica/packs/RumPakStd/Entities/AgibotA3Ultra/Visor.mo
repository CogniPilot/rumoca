// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within RumPakStd.Entities.AgibotA3Ultra;
model Visor "Animated eyes and brows on the front glass of the curved display"
  input Real forward, left, up "Point in the head frame, in m";
  input Real footprint "Projected pixel footprint on the display, in m";
  input Real reflectedX, reflectedY "Reflected view ray in camera coordinates";
  input Real baseR, baseG, baseB "Incident linear material color";
  input Real lateral, vertical "Relative target in the head frame, in m";
  input Real height "Payload center above the floor, in m";
  input Real timeSeconds, instance "Playback time and instance index";
  output Real distance "Negative inside a lit pixel, in mm";
  output Real red, green, blue "Linear light leaving the visor";
protected
  Real x, y, clockSeconds, aa, edge, led, facing, front, rise, strip;
  Real carrying, intent, blink, gazeX, gazeY, dx, dy, halfHeight;
  Real rx, ry, eye, lift, arch, brow, u, v;
equation
  x = 1000*left;
  y = 1000*(up-0.547);
  clockSeconds = timeSeconds+0.87+(instance-117*noEvent(floor(instance/117)))*0.73;
  carrying = min(1.0, max(0.0, (height-0.25)/0.8));
  intent = min(1.0, max(0.0, -(vertical-0.547)*1.1))*(1.0-carrying);
  gazeX = 6.0*min(1.0, max(-1.0, 3.0*lateral))*(1.0-0.8*carrying);
  gazeY = -7.0*intent + 0.65*sin(2.1*clockSeconds);
  blink = min(1.0, max(0.0, 40.0*(cos(1.83*clockSeconds+0.64*sin(0.81*clockSeconds))-0.975)));
  halfHeight = 1.45 + (11.1+1.2*carrying)*(1.0-blink);
  dx = abs(x-gazeX)-29.0;
  dy = y-gazeY;
  rx = abs(dx)-8.0+min(3.5,halfHeight);
  ry = abs(dy)-halfHeight+min(3.5,halfHeight);
  u = max(0.0,rx);
  v = max(0.0,ry);
  eye = sqrt(u*u+v*v) + min(0.0,max(rx,ry)) - min(3.5,halfHeight);
  lift = 2.1*sin(2.7*clockSeconds) + 5.0*4.0*carrying*(1.0-carrying) - 2.0*blink;
  arch = 25.0+lift+0.34*gazeY-0.014*dx*dx+0.12*intent*dx;
  brow = max(abs(dx)-10.4,abs(y-arch)-2.0);
  distance = min(eye,brow);

  // Blend a pixel-wide edge with the LEDs' halo, excluding the back of the glass.
  aa = max(0.35,400*footprint);
  edge = min(1.0,max(0.0,(distance+aa)/(2*aa)));
  facing = min(1.0,max(0.0,(forward-0.103)/0.012));
  front = facing*facing*(3-2*facing);
  led = (1-edge*edge*(3-2*edge)+0.23*exp(-abs(distance)*0.55))*front;

  // The polished face reflects two vertical strip lights.
  rise = min(1.0,max(0.0,(reflectedY+0.5)/0.74));
  strip = exp(-65*abs(abs(reflectedX)-0.63))*rise*rise*(3-2*rise);
  red = baseR*0.42+0.30*strip+0.65*led;
  green = baseG*0.42+0.36*strip+0.85*led;
  blue = baseB*0.42+0.43*strip+1.22*led;
end Visor;
