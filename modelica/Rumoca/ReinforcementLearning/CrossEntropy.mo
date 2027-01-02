// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package CrossEntropy "Diagonal cross-entropy search over neural policy weights"
  function candidate "Draw one policy; the caller owns the random state"
    input Real mean[:];
    input Real deviation[size(mean,1)];
    input Integer seeds[size(mean,1)];
    output Real weights[size(mean,1)];
    output Integer nextSeeds[size(mean,1)];
  protected
    Real noise;
  algorithm
    for i in 1:size(mean,1) loop
      (noise,nextSeeds[i]) := Random.normal(seeds[i]);
      weights[i] := mean[i]+deviation[i]*noise;
    end for;
    annotation(Documentation(info="<html>
<p>Supply one positive random seed per weight along with equally sized vectors of means and
standard deviations. Save the returned seeds for the next draw. Repeating the initial seeds
reproduces the same perturbations.</p>
</html>"));
  end candidate;

  function retain "Replace only the worst elite when this episode is better"
    input Real elite[:, :];
    input Real scores[size(elite,1)];
    input Real weights[size(elite,2)];
    input Real score;
    output Real updated[size(elite,1),size(elite,2)];
    output Real updatedScores[size(elite,1)];
  protected
    Integer worst;
  algorithm
    updated := elite;
    updatedScores := scores;
    worst := 1;
    for i in 2:size(scores,1) loop
      if scores[i]<scores[worst] then
        worst := i;
      end if;
    end for;
    if score>scores[worst] then
      for j in 1:size(weights,1) loop
        updated[worst,j] := weights[j];
      end for;
      updatedScores[worst] := score;
    end if;
    annotation(Documentation(info="<html>
<p>Each row is a policy and each score belongs to the corresponding row. Supply at least one
row. A score equal to the lowest retained score leaves the entire table unchanged.</p>
</html>"));
  end retain;

  function fit "Refit each weight's Gaussian from the retained elite policies"
    input Real elite[:, :];
    input Real minimumDeviation(min=0) = 1;
    output Real mean[size(elite,2)];
    output Real deviation[size(elite,2)];
  protected
    Real variance;
  algorithm
    for j in 1:size(elite,2) loop
      mean[j] := 0;
      for i in 1:size(elite,1) loop
        mean[j] := mean[j]+elite[i,j]/size(elite,1);
      end for;
      variance := 0;
      for i in 1:size(elite,1) loop
        variance := variance+(elite[i,j]-mean[j])^2/size(elite,1);
      end for;
      deviation[j] := max(minimumDeviation,sqrt(variance));
    end for;
    annotation(Documentation(info="<html>
<p>Each column holds one parameter across a nonempty set of policies. The standard deviation
uses the population divisor. The default floor of 1 keeps sampling active even if all policies
have identical weights.</p>
</html>"));
  end fit;

  model Learner "Episode-level search, separate from the fast plant/controller clock"
    parameter Integer randomSeeds[:] "One positive Park–Miller seed per policy weight";
    parameter Integer eliteCount(min=1) = 2 "Number of highest-scoring candidates retained" annotation(Evaluate=true);
    parameter Integer evaluationsPerGeneration(min=1) = 32 "Episode evaluations before each refit";
    parameter Real minimumDeviation(min=0) = 1 "Lower bound on each fitted standard deviation";
    input Boolean ended;
    input Boolean reached;
    input Real score;
    output Boolean trained(start=false,fixed=true);
    output Integer evaluations(start=0,fixed=true);
    output Integer generation(start=1,fixed=true);
    output Real weights[size(randomSeeds,1)](each start=0,each fixed=true);
  protected
    Integer rng[size(randomSeeds,1)](start=randomSeeds,each fixed=true);
    Real mean[size(randomSeeds,1)](each start=0,each fixed=true);
    Real deviation[size(randomSeeds,1)](each start=1,each fixed=true);
    Real elite[eliteCount,size(randomSeeds,1)](each start=0,each fixed=true);
    Real eliteScores[eliteCount](each start=-1e9,each fixed=true);
    Real retained[eliteCount,size(randomSeeds,1)](each start=0,each fixed=true);
    Real scores[eliteCount](each start=-1e9,each fixed=true);
  algorithm
    when ended then
      trained := pre(trained) or reached;
      if not pre(trained) then
        evaluations := pre(evaluations)+1;
        (retained,scores) := retain(pre(elite),pre(eliteScores),pre(weights),score);
        if mod(evaluations,evaluationsPerGeneration)==0 then
          (mean,deviation) := fit(retained,minimumDeviation);
          generation := pre(generation)+1;
        else
          mean := pre(mean);
          deviation := pre(deviation);
          generation := pre(generation);
        end if;
        elite := retained;
        eliteScores := scores;
        if trained then
          weights := pre(weights);
          rng := pre(rng);
        else
          // The first candidate after a refit uses the prior distribution;
          // this explicit event delay keeps search updates separate from sampling.
          (weights,rng) := candidate(pre(mean),pre(deviation),pre(rng));
        end if;
      else
        evaluations := pre(evaluations);
        generation := pre(generation);
        retained := pre(retained);
        scores := pre(scores);
        mean := pre(mean);
        deviation := pre(deviation);
        elite := pre(elite);
        eliteScores := pre(eliteScores);
        weights := pre(weights);
        rng := pre(rng);
      end if;
    end when;
    annotation(Documentation(info="<html>
<p>Supply a pulse on <code>ended</code> after evaluating the current
<code>weights</code>. The learner retains up to <code>eliteCount</code>
highest-scoring candidates across generations. Every
<code>evaluationsPerGeneration</code> evaluations it refits the sampling
distribution. The candidate drawn on the refit event uses the preceding
distribution. The next episode-end event uses the updated distribution.</p>
</html>"));
  end Learner;
  annotation(Documentation(info="<html>
<p>Cross-entropy search treats an entire policy as a candidate. It samples
policy weights from a diagonal Gaussian, keeps the highest-scoring
candidates, and periodically fits the Gaussian to the retained weights.</p>
<h4>Typical use</h4>
<p>Connect <a href='modelica://Rumoca.ReinforcementLearning.CrossEntropy.Learner'>Learner</a>
to the task's episode-end signal and score. Evaluate the task with the
current <code>weights</code> before sending that episode's score. The learner
starts with all weights at zero. A rising <code>ended</code> event records the
score and selects the next weights. When <code>reached</code> is true at that
event, the learner keeps the successful policy.</p>
<h4>Reference</h4>
<p><a href='https://doi.org/10.1007/s10479-005-5724-z'>de Boer et al. (2005), A Tutorial on the Cross-Entropy Method</a></p>
</html>"));
end CrossEntropy;
