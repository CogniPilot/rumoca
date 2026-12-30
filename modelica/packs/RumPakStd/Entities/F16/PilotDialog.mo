// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model PilotDialog "COM2 recording script in formation order, shared by live and recorded speech"
  // Falcon lead steadies the team, Two is exuberant, Three is brief, Four is dry.
  // Viper lead loves a close race, Two is understated, Three is intense, Four is encouraging.
  parameter String voices[8] = {"am_michael", "af_heart", "am_puck", "af_sarah",
    "af_bella", "af_nicole", "am_fenrir", "bf_emma"};
  parameter Real steady[8] = {1.06, 1.03, 1.06, 1.09, 1.02, 1.10, 1.06, 1.02};
  parameter Real warning[8] = {1.23, 1.17, 1.20, 1.24, 1.19, 1.28, 1.19, 1.21};
  parameter Real recovery[8] = {0.96, 0.98, 0.98, 0.99, 0.96, 1.02, 0.97, 0.96};
  parameter Real cheer[8] = {1.113, 1.0815, 1.113, 1.1445, 1.071, 1.155, 1.113, 1.071};

  parameter String groups[2] = {"Falcon", "Viper"};
  parameter String numbers[8] = {"one", "two", "three", "four", "five", "six", "seven", "eight"};
  parameter String common[12] = {"check", "airborne", "contact", "tracking", "launch",
    "guns", "incoming", "clear", "hit", "fire", "out", "won"};
  parameter String addressed[2] = {"down", "close"} "{seat} expands to a spoken call sign";

  record Confirmation
    parameter String clip, words;
    parameter String voice="af_bella";
    parameter Real speed=1.045;
    parameter String scope="entity" "Publish under the pack effects directory";
  end Confirmation;
  Confirmation chaff(clip="alert-chaff", words="Chaff released.");
  Confirmation flare(clip="alert-flare", words="Flare released.");

  Confirmation terrain(clip="alert-terrain", words="Terrain. Terrain.", scope="shared");
  Confirmation pull_up(clip="alert-pull-up", words="Pull up! Pull up!", scope="shared");
  Confirmation altitude(clip="alert-altitude", words="Altitude. Altitude.", scope="shared");
  Confirmation caution(clip="alert-caution", words="Caution. Caution.", scope="shared");
  Confirmation gear(clip="alert-gear", words="Check gear.", scope="shared");
  Confirmation stall(clip="alert-stall", words="Stall. Stall.", scope="shared");
  Confirmation airspeed(clip="alert-airspeed", words="Check airspeed.", scope="shared");
  Confirmation over_speed(clip="alert-over-speed", words="Over speed. Over speed.", scope="shared");
  Confirmation low_fuel(clip="alert-low-fuel", words="Fuel low.", scope="shared");
  Confirmation autopilot_off(clip="alert-autopilot-off", words="Autopilot off.", scope="shared");
  Confirmation flight_control(clip="alert-flight-control", words="Flight control. Flight control.", scope="shared");

  record Call
    parameter String words[8];
    parameter String delivery[8] "Select a tempo for each voice. Cheer also raises pitch.";
  end Call;

  Call checkCall(
    words={
      "Falcon Two, this is Falcon One. Radio check.", "This is Falcon Two. Loud and clear!",
      "Falcon Three checking in.", "Falcon Four here. Still listening.",
      "Viper Two, this is Viper One. You ready?", "Viper Two here. Absolutely.",
      "Viper Three ready to fly.", "This is Viper Four. Right behind you."},
    delivery={"steady", "steady", "steady", "steady", "steady", "steady", "steady", "steady"});

  Call airborneCall(
    words={
      "Okay, we're up.", "Hey, we're flying!",
      "Off the runway.", "Well, that went smoothly.",
      "And we're off!", "Nice and easy.",
      "Airborne.", "I'm up. You're clear."},
    delivery={"steady", "cheer", "steady", "steady", "cheer", "steady", "steady", "steady"});

  Call contactCall(
    words={
      "There. I see them.", "Oh! There they are!",
      "Contact.", "Found some company.",
      "Hey, look who showed up!", "I've got a visual.",
      "There! I see movement!", "Eyes on. I've got you covered."},
    delivery={"steady", "steady", "steady", "steady", "steady", "steady", "steady", "steady"});

  Call trackingCall(
    words={
      "I've got them. Stay with me.", "Yes! I've got a lock!",
      "Locked.", "That's the one.",
      "I've got them!", "There we go. Locked.",
      "Got a lock!", "I'm on them now."},
    delivery={"steady", "steady", "steady", "steady", "steady", "steady", "steady", "steady"});

  Call launchCall(
    words={
      "One away.", "There it goes!",
      "Missile away.", "It's on its way.",
      "Here we go!", "It's away.",
      "Away!", "One's away. Watch it go!"},
    delivery={"warning", "warning", "warning", "warning", "warning", "warning", "warning", "warning"});

  Call gunsCall(
    words={
      "Taking the shot!", "Guns, guns!",
      "Firing.", "Taking my shot.",
      "I'm firing!", "Guns.",
      "Guns! Guns! Guns!", "I've got a shot!"},
    delivery={"warning", "warning", "warning", "warning", "warning", "warning", "warning", "warning"});

  Call incomingCall(
    words={
      "Missile! It's on me!", "Whoa! Incoming!",
      "Missile inbound!", "Uh, a little help here?",
      "Oh no! It's coming right at me!", "I've got one on me!",
      "Missile! Missile!", "Heads up! Incoming!"},
    delivery={"warning", "warning", "warning", "warning", "warning", "warning", "warning", "warning"});

  Call clearCall(
    words={
      "Okay... I'm clear.", "Oh, wow! That was close!",
      "Threat gone.", "Well, that was fun.",
      "Whoa! Did you see that?", "It's gone. I'm okay.",
      "Lost it!", "All clear. I'm still with you."},
    delivery={"recovery", "cheer", "recovery", "recovery", "cheer", "recovery", "cheer", "recovery"});

  Call hitCall(
    words={
      "Ah! I'm hit!", "Hey! That one got me!",
      "Taking damage!", "Ouch! Felt that one!",
      "Whoa! Took a hit!", "Oh! I've been hit!",
      "I'm hit! I'm hit!", "They got me! Still flying!"},
    delivery={"warning", "warning", "warning", "warning", "warning", "warning", "warning", "warning"});

  Call fireCall(
    words={
      "I'm on fire! Stay clear!", "Oh no! I'm on fire!",
      "Fire on board!", "Okay, that's a lot of smoke!",
      "Fire! I can't hold it!", "I've got a fire!",
      "Fire! I'm losing it!", "I'm burning! Give me room!"},
    delivery={"warning", "warning", "warning", "warning", "warning", "warning", "warning", "warning"});

  Call outCall(
    words={
      "One down. Nice work!", "Woo-hoo! Got 'em!",
      "One out.", "Well, that did it.",
      "Yes! We got 'em!", "There's one less.",
      "Got one!", "Beautiful! One down!"},
    delivery={"cheer", "cheer", "steady", "steady", "cheer", "steady", "cheer", "cheer"});

  Call wonCall(
    words={
      "All clear. Let's head home.", "Yes! We did it!",
      "We're clear.", "That'll do nicely.",
      "Woo-hoo! That's a win!", "Okay... now I can breathe.",
      "That's it! We won!", "Great flying, everyone!"},
    delivery={"recovery", "cheer", "recovery", "recovery", "cheer", "recovery", "cheer", "cheer"});

  Call downCall(
    words={
      "We lost {seat}!", "They got {seat}!",
      "{seat} is down!", "Oh, they got {seat}!",
      "They got {seat}!", "We lost {seat}!",
      "{seat} went down!", "{seat} is out! Stay with me!"},
    delivery={"warning", "warning", "warning", "warning", "warning", "warning", "warning", "warning"});

  Call closeCall(
    words={
      "{seat}, save some room for the wheels.", "{seat}, cutting it a bit close there, aren't you, buddy?",
      "{seat}, mind the trees.", "{seat}, checking the grass for us?",
      "{seat}! Trying to land already?", "{seat}... the view better down there?",
      "{seat}, leave those trees alone!", "{seat}, how about a little more sky?"},
    delivery={"steady", "steady", "steady", "steady", "steady", "steady", "steady", "steady"});
end PilotDialog;
