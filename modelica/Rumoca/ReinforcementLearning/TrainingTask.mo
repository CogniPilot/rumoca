// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
record TrainingTask "A policy training task advertised by a model pack"
  parameter String id "Unique lowercase task ID for links and saved runs";
  parameter String kind="native" "Trainer interface provided by the local Lab installation";
  parameter String entity "Fully qualified Modelica class shown in the model browser";
  parameter String name "Display name of the entity";
  parameter String world "Name of the training world";
  parameter String title "Action to learn";
  parameter String method "Learning algorithm";
  parameter String engine "Execution engine shown with the algorithm";
  parameter Boolean reference=false "Offer this task as an external comparison alongside the native trainer";
  parameter String description "Goal of the task and relevant limitations";
  parameter Integer steps(min=1) "Policy decisions per world in one learner update";
  parameter Real dt(unit="s",min=0) "Time between policy decisions";
  parameter Real rewardScale(min=0)=0.0 "Nominal reward per decision for display. Zero keeps raw units";

  annotation(Documentation(info="<html>
<p>Add a constant instance to the <code>TrainingTasks</code> model at the root
of a model pack. Use literal field values and the full class path shown in
the model browser, such as <code>Local.Entities.Cart.Plant</code>.
Component names are local to the pack. Give each task a globally unique ID
of up to 64 characters starting with a lowercase letter and using lowercase
letters, digits or hyphens.</p>
<p>Regenerate the training views after changing a declaration. Lab groups tasks
by entity and world, then offers the methods installed for that task.</p>
<p>Use the decision interval and rollout length of the trainer.
The optional scale changes the displayed reward only. The local deployment
supplies executables, assets and available batch sizes.</p>
</html>"));
end TrainingTask;
