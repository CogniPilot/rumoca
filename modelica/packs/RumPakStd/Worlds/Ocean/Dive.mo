within RumPakStd.Worlds.Ocean;
model Dive "Inspect the two surveyed wrecks with Piccard"
  extends RumPakStd.Entities.Piccard.Dive(
    redeclare model Environment=World,
    system(surveyPlan=Harbor.SurveyRoute.plan));
end Dive;
