// SPDX-License-Identifier: Apache-2.0
model SectionMask "Evaluate the pitched NACA solid damping field at cell centers"
  input Real x,y,camber,position,thickness,angle;
  constant Real eps=0.6*4/112;
  Real mask(start=0);
protected
  Real s=x*cos(angle)-y*sin(angle),n=x*sin(angle)+y*cos(angle);
  Real z=noEvent(if s<position then camber/position^2*(2*position*s-s^2)
         else camber/(1-position)^2*(1-2*position+2*position*s-s^2));
  Real t=5*thickness*(.2969*sqrt(max(0,s))+s*(-.126+s*(-.3516+s*(.2843-.1036*s))));
equation
  der(mask)=0.125/0.02*(1-tanh((abs(n-z)-sqrt(t*t+eps*eps))/eps))
    *(1+tanh(s/(0.8*4/112)))*(1+tanh((1-s)/(0.8*4/112)));
end SectionMask;
