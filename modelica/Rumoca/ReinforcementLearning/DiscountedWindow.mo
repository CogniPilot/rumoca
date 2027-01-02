// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
package DiscountedWindow "Finite-horizon return, episode boundaries and backward weights"
  function advance "Accumulate a transition and the coefficients of its reward and bootstrap"
    input Real previous[3] "Accrued return, next discount and sum of closed episodes";
    input Real reward;
    input Real value "Predicted value after applying the action, before any reset";
    input Real restartValue "Predicted value at the independent reset state";
    input Real gamma(min=0,max=1);
    input Boolean terminated;
    input Boolean timeout;
    input Boolean last;
    input Boolean includeRestartValue=true "Value the new episode if the last transition resets";
    output Real next[3];
    output Real rewardWeight;
    output Real valueWeight;
  protected
    Real accrued,discount;
    Boolean done;
  algorithm
    done := terminated or timeout;
    rewardWeight := previous[2];
    accrued := previous[1]+rewardWeight*reward;
    discount := rewardWeight*gamma;
    valueWeight := if (done or last) and not terminated then discount else 0;
    if done or last then
      next := {0.0,1.0,previous[3]+(accrued+valueWeight*value)};
      if done and last and includeRestartValue then
        next[3] := next[3]+restartValue;
      end if;
    else
      next := {accrued,discount,previous[3]};
    end if;
    annotation(Documentation(info="<html>
<p>Start an empty window at <code>{0,1,0}</code>. A timeout can bootstrap the last
observation, while a true termination gives it zero weight. If the final step also resets,
<code>includeRestartValue</code> defaults to true.</p>
</html>"));
  end advance;

  annotation(Documentation(info="<html>
<p>Initialize each independent lane with <code>{0,1,0}</code>. Use the third
component of the final output as the return. A terminal transition earns its
own reward. A timeout also earns the discounted bootstrap from the state
immediately before reset. Subsequent episodes start with unit discount.</p>
<p>The two weights are the partial derivatives of that return with respect to
the reward and the value at the end of this transition. Multiply them by the
loss seed before propagating through the task and critic. A reset state is
independent of the preceding actions. Discard its state cotangent at the
boundary even when a value at restart is included in the forward objective.</p>
</html>"));
end DiscountedWindow;
