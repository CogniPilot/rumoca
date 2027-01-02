within Rumoca.Estimation;
package LinearKalman
  "Linear Kalman filter: predict and update for a linear Gaussian model"
  annotation(Documentation(info="<html>
<p>The two steps of a discrete-time linear Kalman filter for
<code>x[k+1] = F x[k] + w</code> and <code>z = H x + v</code>, with
<code>Cov(w) = Q</code> and <code>Cov(v) = R</code>. Call
<code>predict</code> once per filter step and <code>update</code> when a
measurement arrives; prediction transforms the covariance by <code>F</code> before adding
<code>Q</code>. An accepted measurement can reduce uncertainty in observed
directions. A rejected update leaves the predicted estimate and covariance intact.</p>
</html>"));
end LinearKalman;
