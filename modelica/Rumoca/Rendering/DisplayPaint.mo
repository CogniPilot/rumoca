within Rumoca.Rendering;
package DisplayPaint "Device-independent drawing operations for instrument surfaces"
  model StrokeVertex "Bounds of a clipped line or solid rectangle in clip space"
    input Real x0,y0,x1,y1,left,top,right,bottom;
    input Real thickness,cornerX,cornerY,pixelsX,pixelsY;
    output Real x,y;
  protected
    Real radius,xMin,yMin,xMax,yMax;
  equation
    radius = 0.5*(thickness + 1);
    xMin = max(left,min(x0,x1) - radius);
    yMin = max(top,min(y0,y1) - radius);
    xMax = max(xMin,min(right,max(x0,x1) + radius));
    yMax = max(yMin,min(bottom,max(y0,y1) + radius));
    x = 2*(xMin + cornerX*(xMax - xMin))/pixelsX - 1;
    y = 1 - 2*(yMin + cornerY*(yMax - yMin))/pixelsY;
  end StrokeVertex;

  model StrokeAlpha "Round line caps and one pixel of edge smoothing. Zero width fills the clip rectangle"
    input Real x0,y0,x1,y1,x,y,thickness,opacity;
    output Real alpha;
  protected
    Real dx,dy,t,ex,ey,distance;
  equation
    dx = x1 - x0;
    dy = y1 - y0;
    t = min(1,max(0,((x - x0)*dx + (y - y0)*dy)/max(0.0001,dx*dx + dy*dy)));
    ex = (x - x0) - t*dx;
    ey = (y - y0) - t*dy;
    distance = sqrt(ex*ex + ey*ey);
    alpha = noEvent(if thickness <= 0 then opacity else
      opacity*min(1,max(0,0.5*(thickness + 1) - distance)));
  end StrokeAlpha;

  model TileVertex "Rotate a chart tile about the instrument centre"
    input Real u,v,width,height,cornerX,cornerY,cosine,sine;
    output Real x,y;
  protected
    Real dx,dy;
  equation
    dx = u + cornerX*width - 0.5;
    dy = v + cornerY*height - 0.5;
    x = 2*(cosine*dx - sine*dy);
    y = -2*(sine*dx + cosine*dy);
  end TileVertex;

  model ChartTint "Apply the chart overlay specified by the display"
    input Real r,g,b,shadeR,shadeG,shadeB,amount;
    output Real red,green,blue;
  equation
    red = r*(1 - amount) + shadeR*amount/255;
    green = g*(1 - amount) + shadeG*amount/255;
    blue = b*(1 - amount) + shadeB*amount/255;
  end ChartTint;

  model CameraTint "Adjust the monochrome camera feed before overlaying symbology"
    input Real r,g,b,gain,contrast;
    output Real red,green,blue;
  protected
    Real level,value;
  equation
    level = (0.2126*r + 0.7152*g + 0.0722*b)*gain;
    value = min(1,max(0,(level - 0.5)*contrast + 0.5));
    red = 76*value/255;
    green = 218*value/255;
    blue = 125*value/255;
  end CameraTint;

  model StraightColor "Convert a premultiplied sample to the material's straight RGBA"
    input Real r,g,b,a;
    output Real red,green,blue,alpha;
  protected
    Real divisor;
  equation
    divisor = max(1/255,a);
    red = r/divisor;
    green = g/divisor;
    blue = b/divisor;
    alpha = a;
  end StraightColor;
  model MipColor "Box filter straight RGBA while keeping invisible pixels out of the colour average"
    input Real r0,g0,b0,a0,r1,g1,b1,a1,r2,g2,b2,a2,r3,g3,b3,a3;
    output Real red,green,blue,alpha;
  protected
    Real divisor;
  equation
    alpha = (a0 + a1 + a2 + a3)/4;
    divisor = max(1/255,4*alpha);
    red = (r0*a0 + r1*a1 + r2*a2 + r3*a3)/divisor;
    green = (g0*a0 + g1*a1 + g2*a2 + g3*a3)/divisor;
    blue = (b0*a0 + b1*a1 + b2*a2 + b3*a3)/divisor;
  end MipColor;
  annotation(Documentation(info="<html>
<p>Pass pixel bounds and the logical surface dimensions to <code>StrokeVertex</code>. The
vertical axis reverses on conversion to clip space. In <code>StrokeAlpha</code>, zero
thickness fills the rectangle, so use zero opacity to hide it.</p>
</html>"));
end DisplayPaint;
