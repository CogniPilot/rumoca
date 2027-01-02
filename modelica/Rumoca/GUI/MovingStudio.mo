// SPDX-License-Identifier: Apache-2.0
within Rumoca.GUI;
package MovingStudio "Inspection views and controls for the Moving Company laboratory"
  partial model Camera
    output Real x, y, z, distance, yaw, pitch;
  end Camera;

  partial model Course
    extends Camera;
    input Real west, south, east, north;
  protected
    Real diagonal;
  equation
    diagonal = sqrt((east-west)^2+(north-south)^2);
  end Course;

  model Overview
    extends Course;
    input Real turns;
  equation
    x = (west+east)/2;
    y = noEvent(if turns>0 then .76 else .68);
    z = noEvent(if turns>0 then -(south+north)/2 else .10);
    distance = noEvent(if turns>0 then diagonal*1.52 else max(9.3,diagonal*1.15));
    yaw = noEvent(if turns>0 then -.65 else -.57);
    pitch = noEvent(if turns>0 then .53 else .315);
  end Overview;

  model Stairs
    extends Course;
  equation
    x = (west+east)/2+.8;
    y = .80;
    z = -(south+north)/2;
    distance = diagonal*1.08;
    yaw = -1.07;
    pitch = .42;
  end Stairs;

  model Robot
    extends Camera;
    input Real approachE, approachN;
  equation
    x = approachE;
    y = .75;
    z = -approachN;
    distance = 4.08;
    yaw = 1.09;
    pitch = .12;
  end Robot;

  model Head
    extends Camera;
    input Real approachE;
  equation
    x = approachE-.012;
    y = 1.577;
    z = 0;
    distance = .55;
    yaw = 2.36;
    pitch = .07;
  end Head;

  model Hand
    extends Camera;
    input Real approachE;
  equation
    x = approachE+.102;
    y = .804;
    z = .257;
    distance = .46;
    yaw = 1.15;
    pitch = .09;
  end Hand;

  partial model Parcel
    extends Camera;
    input Real pickupE, pickupN;
  equation
    x = pickupE;
    z = -pickupN;
  end Parcel;

  model Lift
    extends Parcel;
    input Real center;
  equation
    y = center+.052;
    distance = 1.94;
    yaw = -.81;
    pitch = .22;
  end Lift;

  model Grip
    extends Parcel;
    input Real slot;
  equation
    y = slot+.048;
    distance = .76;
    yaw = -.105;
    pitch = .05;
  end Grip;

  model Handle
    extends Parcel;
    input Real slot, heading;
  equation
    y = slot;
    distance = .62;
    yaw = heading;
    pitch = 0;
  end Handle;

  model Box
    extends Parcel;
    input Real center, height, heading;
  equation
    y = center;
    distance = max(1.42,height*2.85);
    yaw = heading-.98;
    pitch = .39;
  end Box;

  model Orbit "Drag in logical pixels and wheel zoom, with optional ground-plane pan"
    input Real batch, pan, dx, dy, wheel, distance, yaw, pitch, viewportHeight, hitRange;
    output Real nextYaw, nextPitch, nextDistance, shiftX, shiftZ, focus;
  protected
    Real gain, minimum, maximum, nearLimit, farLimit, scale;
  equation
    gain = noEvent(if batch>0 then .006 else .007);
    minimum = noEvent(if batch>0 then .06 else 0);
    maximum = noEvent(if batch>0 then 1.56 else 1.54);
    nearLimit = noEvent(if batch>0 then 1.25 else .45);
    farLimit = noEvent(if batch>0 then 4000 else 22);
    scale = pan*distance/max(viewportHeight,1);
    shiftX = -(cos(yaw)*dx + sin(yaw)*dy)*scale;
    shiftZ = -(cos(yaw)*dy - sin(yaw)*dx)*scale;
    nextYaw = yaw-(1-pan)*dx*gain;
    nextPitch = min(maximum,max(minimum,pitch+(1-pan)*dy*(gain-.001)));
    nextDistance = min(farLimit,max(nearLimit,distance*exp(.001*wheel)));
    focus = noEvent(if batch>0 and distance>13 and hitRange<2*distance then
      1-nextDistance/max(distance,1) else 0);
  end Orbit;

  model Viewport "Reserve the unobstructed part of the lift replay between header and toolbar"
    input Real width, height, pixelRatio, batch, inset, header, footer;
    output Real aspect, ratio, offset;
  equation
    aspect = width/max(1,height);
    ratio = noEvent(if batch>0 then min(1.5,max(1.2,pixelRatio)) else min(2,max(1.5,pixelRatio)));
    offset = inset*(height-footer-header)/2;
  end Viewport;

  model Lens
    input Real distance, pitch, aspect, batch;
    output Real radius, polar;
  equation
    radius = noEvent(if batch>0 then distance else distance*max(1,1.65/max(.0001,aspect)));
    polar = atan2(1,0)-pitch;
  end Lens;

  model Grid "Training cells are laid out in rows, with a single shared footprint for picking"
    input Real count;
    output Real columns, rows, pitchX, pitchZ, width, depth;
  equation
    columns = 64;
    rows = noEvent(floor((count+columns-1)/columns));
    pitchX = 11;
    pitchZ = 10;
    width = columns*pitchX;
    depth = rows*pitchZ;
  end Grid;

  model Cell "Centre the course bounds in the cell and batch neighbouring cells together"
    input Real id, columns, rows, pitchX, pitchZ, west, south, east, north, approachE;
    output Real cx, cz, x, z, robotX, chunk;
  protected
    Real column, row;
  equation
    row = noEvent(floor(id/columns));
    column = id-row*columns;
    cx = (column-(columns-1)/2)*pitchX;
    cz = (row-(rows-1)/2)*pitchZ;
    x = cx-(west+east)/2;
    z = cz+(south+north)/2;
    robotX = x+approachE;
    chunk = noEvent(floor(column/8)+floor(row/8)*columns);
  end Cell;

  model Pick "Map ground-plane hits to cells, rejecting the margin and any missing last cells"
    input Real x, z, count, columns, rows, pitchX, pitchZ;
    output Real id;
  protected
    Real column, row;
  equation
    column = noEvent(floor(x/pitchX+columns/2));
    row = noEvent(floor(z/pitchZ+rows/2));
    id = noEvent(if column<0 or column>=columns or row<0 or column+row*columns>=count then
      -1 else column+row*columns);
  end Pick;

  model FleetView
    extends Camera;
    input Real allCells, inspect, centerX, centerZ, robotX, robotZ, width, depth, aspect;
  equation
    x = noEvent(if allCells>0 then 0 elseif inspect>0 then robotX else centerX);
    y = noEvent(if allCells>0 then 0 else .84);
    z = noEvent(if allCells>0 then 0 elseif inspect>0 then robotZ else centerZ);
    yaw = noEvent(if allCells>0 then -.10 elseif inspect>0 then 1.01 else -.56);
    pitch = noEvent(if allCells>0 then 1.13 elseif inspect>0 then .19 else .6);
    distance = noEvent(if allCells>0 then max((width+.1*depth)/max(aspect,.0001),depth+.1*width)*1.78+.25*depth
      elseif inspect>0 then 4.2 else 41);
  end FleetView;
  annotation(Documentation(info="<html>
<p>The inspection views share a layout with the training grid. Convert pointer motion in
logical pixels for view changes. A ground-plane selection must fall in an occupied cell,
outside the margin.</p>
</html>"));
end MovingStudio;
