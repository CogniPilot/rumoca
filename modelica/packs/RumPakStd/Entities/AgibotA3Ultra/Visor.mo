// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within RumPakStd.Entities.AgibotA3Ultra;
model Visor "Signed distance to two animated eyes and brows on the curved display"
  input Real x, y "Display coordinates in mm, measured from the visor center";
  input Real lateral, vertical "Relative target in the head frame, in m";
  input Real height "Payload center above the floor, in m";
  input Real clockSeconds "Playback time with a per-instance blink phase";
  output Real distance "Negative inside a lit pixel, in mm";
protected
  Real carrying, intent, blink, gazeX, gazeY, dx, dy, halfHeight;
  Real rx, ry, eye, lift, arch, brow, u, v;
equation
  carrying = min(1.0, max(0.0, (height-0.25)/0.8));
  intent = min(1.0, max(0.0, -vertical*1.1))*(1.0-carrying);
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
end Visor;
