within RumPakStd.Entities.F16;
model FlightExercise "Reference distribution for a circuit tracking rollout"
  input Real rollDraw(min=0,max=1), pathDraw(min=0,max=1), speedDraw(min=0,max=1);
  output Real bank(unit="rad"), path(unit="rad"), speed(unit="m/s");
equation
  bank=0.88*(rollDraw-0.5);
  path=0.13*(pathDraw-0.5);
  speed=190+32*(speedDraw-0.5);
end FlightExercise;
