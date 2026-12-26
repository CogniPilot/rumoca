within RumPakStd.Entities.Hobie16;
model System "World-coupled Hobie16"
  parameter Rumoca.Marine.Sailing.Fidelity fidelity=Rumoca.Marine.Sailing.Fidelity.Detailed
    "Default for the rig fidelity switches";
  parameter Boolean rigidStays=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Use straight fixed stays and omit wire loads and halyard adjustment";
  parameter Boolean fixedSheets=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Use commanded sail angles and omit elastic sheet and traveler dynamics";
  parameter Boolean rigidMast=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Omit mast bending while retaining rotation at the step";
  extends RumPakStd.Systems.SailingSystem(
    redeclare model Vessel=Plant,
    plant(fidelity=fidelity,rigidStays=rigidStays,fixedSheets=fixedSheets,rigidMast=rigidMast));
end System;
