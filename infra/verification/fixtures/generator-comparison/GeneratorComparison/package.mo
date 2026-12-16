within;
package GeneratorComparison
  "Matched fixtures for comparing generated embedded C with other code generators"
  // These functions copy the strapdown navigation filter's process covariance
  // step from the models corpus, call for call and operation for operation, so the fixture and
  // the equations the other generators were given cannot drift apart when that
  // corpus moves. Changing anything here changes the pinned fixture digest.

  function transformDense "T * covariance * T'"
    input Real T[:, :];
    input Real covariance[size(T, 2), size(T, 2)];
    output Real result[size(T, 1), size(T, 1)];
  protected
    Real product[size(T, 1), size(T, 2)];
  algorithm
    product := T * covariance;
    result := product * transpose(T);
    annotation(Inline=false);
  end transformDense;

  function transformCovariance "Covariance under a linear map"
    input Real transform[:, :];
    input Real covariance[size(transform, 2), size(transform, 2)];
    output Real transformedCovariance[size(transform, 1), size(transform, 1)];
  algorithm
    transformedCovariance := transformDense(transform, covariance);
    annotation(Inline=false);
  end transformCovariance;

  function discreteTransition
    "Third-order discretization of a held continuous tangent transition"
    input Real A[:, size(A, 1)];
    input Real dt(unit = "s");
    output Real transition[size(A, 1), size(A, 2)];
  protected
    Real scaledA[size(A, 1), size(A, 2)];
    Real scaledA2[size(A, 1), size(A, 2)];
  algorithm
    scaledA := A * dt;
    scaledA2 := scaledA * scaledA;
    transition := identity(size(A, 1)) + scaledA
      + 0.5 * scaledA2 + (1.0 / 6.0) * scaledA2 * scaledA;
  end discreteTransition;

  function symmetrize "Average a square matrix with its transpose"
    input Real A[:, size(A, 1)];
    output Real symmetricA[size(A, 1), size(A, 2)];
  algorithm
    symmetricA := 0.5 * (A + transpose(A));
  end symmetrize;

  function discreteProcessCovariance
    "Simpson approximation of the exact held-input covariance integral"
    input Real A[15, 15];
    input Real G[15, 12];
    input Real continuousNoise[12, 12];
    input Real dt(unit = "s");
    output Real covariance[15, 15];
  protected
    Real drivenNoise[15, 15];
    Real halfTransition[15, 15];
    Real fullTransition[15, 15];
  algorithm
    drivenNoise := transformCovariance(G, continuousNoise);
    halfTransition := discreteTransition(A, 0.5 * dt);
    fullTransition := discreteTransition(A, dt);
    covariance := symmetrize((dt / 6.0) * (
      drivenNoise
        + 4.0 * transformCovariance(halfTransition, drivenNoise)
        + transformCovariance(fullTransition, drivenNoise)));
  end discreteProcessCovariance;

  block DiscreteProcessCovariance
    "The 15-state discrete process covariance step, alone"
    parameter Real samplePeriod = 0.01;
    input Real A[15, 15];
    input Real G[15, 12];
    input Real Q[12, 12];
    input Real dt;
    output Real P[15, 15](each start = 0.0, each fixed = true);
  algorithm
    when sample(0.0, samplePeriod) then
      P := discreteProcessCovariance(A, G, Q, dt);
    end when;
  end DiscreteProcessCovariance;
end GeneratorComparison;
