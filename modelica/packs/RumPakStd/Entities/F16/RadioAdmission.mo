within RumPakStd.Entities.F16;
model RadioAdmission "Reserve a single COM2 attempt before sampling its probability"
  input Real team, receiverTeam, health, pending;
  input Real now(unit="s"), available(unit="s"), cooldown(unit="s"), lifetime(unit="s");
  output Real eligible;
  output Real nextAttempt(unit="s") "A skipped optional line still consumes the cooldown";
  output Real deadline(unit="s") "Listener clock, independent of simulation speed";
equation
  eligible = noEvent(if abs(team - receiverTeam) < 0.5 and health > 0 and
    pending <= 0 and now >= available then 1 else 0);
  nextAttempt = now + cooldown;
  deadline = now + lifetime;
end RadioAdmission;
