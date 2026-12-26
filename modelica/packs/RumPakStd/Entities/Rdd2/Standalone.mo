within RumPakStd.Entities.Rdd2;
model Standalone "Fly without an external command provider"
  extends System(command(u=motor));
  input Real motor[4](each min=0,each max=1)=zeros(4) "Normalized commands in rotor order";
end Standalone;
