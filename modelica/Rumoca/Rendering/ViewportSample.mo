// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package ViewportSample "Shadow maps, diagnostic overlays and texture reconstruction in the viewport"
  model ProjectPoint "Transform a homogeneous vector, converting depth only on the last projection"
    input Real x, y, z, w, toClip;
    input Real m11,m21,m31,m41,m12,m22,m32,m42,m13,m23,m33,m43,m14,m24,m34,m44
      "Column-major transform with symmetric clip depth range";
    output Real clipX, clipY, clipZ, clipW;
  protected
    Real depth;
  equation
    clipX = m11*x + m12*y + m13*z + m14*w;
    clipY = m21*x + m22*y + m23*z + m24*w;
    depth = m31*x + m32*y + m33*z + m34*w;
    clipW = m41*x + m42*y + m43*z + m44*w;
    clipZ = noEvent(if toClip > 0 then (depth + clipW)/2 else depth);
  end ProjectPoint;

  model ShadowCoverage "Material alpha test for the sun depth pass"
    input Real texelAlpha, opacity, cutoff;
    output Real covered;
  equation
    covered = noEvent(if texelAlpha*opacity < cutoff then 0 else 1);
  end ShadowCoverage;

  model DiagnosticInk "Saturate tinted vertex colours before display encoding"
    input Real r,g,b,tintR,tintG,tintB;
    output Real red,green,blue;
  equation
    red = min(1,max(0,r*tintR));
    green = min(1,max(0,g*tintG));
    blue = min(1,max(0,b*tintB));
  end DiagnosticInk;

  model MipCorner "Map the covering triangle to the preceding level's top-left texture origin"
    input Real corner "Zero-based vertex of the covering triangle";
    output Real clipX, clipY, u, v;
  equation
    clipX = noEvent(if corner > 0.5 and corner < 1.5 then 3 else -1);
    clipY = noEvent(if corner > 1.5 then 3 else -1);
    u = (1 + clipX)/2;
    v = (1 - clipY)/2;
  end MipCorner;
  annotation(Documentation(info="<html>
<p>When chaining homogeneous transforms with <code>ProjectPoint</code>, convert depth only on
the last projection. Applying that conversion twice changes the depth used to compare a
surface with the shadow map.</p>
</html>"));
end ViewportSample;
