within Rumoca.Marine.Sensors;
function dvlWorldPoints "Measured bottom-lock intercepts in world ENU, including the DVL mounting offset"
  input Real position[3], roll, pitch, yaw, ranges[4], beams[4,3];
  input Real sensorMount[3]={0,0,-.15};
  output Real points[4,3];
protected
  Real cr=cos(roll),sr=sin(roll),cp=cos(pitch),sp=sin(pitch),cy=cos(yaw),sy=sin(yaw);
  Real body[3],forwardLevel,portLevel;
algorithm
  for beam in 1:4 loop
    body:=sensorMount+ranges[beam]*beams[beam,:];
    forwardLevel:=cp*body[1]+sp*(sr*body[2]+cr*body[3]);
    portLevel:=cr*body[2]-sr*body[3];
    points[beam,:]:=position+{cy*forwardLevel-sy*portLevel,sy*forwardLevel+cy*portLevel,
      -sp*body[1]+cp*(sr*body[2]+cr*body[3])};
  end for;
end dvlWorldPoints;
