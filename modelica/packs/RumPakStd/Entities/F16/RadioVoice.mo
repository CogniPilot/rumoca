within RumPakStd.Entities.F16;
model RadioVoice "Recorded callsigns first, then the lowest spare voice in roster order"
  input Real team(min=1,max=2);
  input Real ordinal(min=0) "Earlier pilots on this team";
  input Real opponents(min=0) "All seats reserved by the other team";
  input Real capacity(min=0) "Available recordings";
  output Real index "Zero-based bank index in a roster no larger than the bank";
  output Real named "Only a matching callsign can perform a radio check";
protected
  Real halfBank, spare;
equation
  halfBank = noEvent(floor(capacity/2));
  named = noEvent(if ordinal < halfBank then 1 else 0);
  // At most one side can overflow. Skip reserved opponents and, for an odd
  // bank, use the unpaired last recording after both named halves are full.
  spare = opponents + ordinal - halfBank;
  index = noEvent(if named > 0 then (team - 1)*halfBank + ordinal
    elseif team > 1 and spare < halfBank then spare else halfBank + spare);
end RadioVoice;
