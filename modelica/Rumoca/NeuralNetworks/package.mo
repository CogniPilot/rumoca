within Rumoca;

package NeuralNetworks "Shape-static neural-network inference primitives"
  annotation(Documentation(info = "<html>
<h4>Start with two inputs</h4>
<p>Evaluate a linear layer and normalize its scores. The rows of the weight matrix
select the first input, the second input and their sum.</p>
<pre>model Scores
  Real logits[3] = Rumoca.NeuralNetworks.dense({1,2}, [1,0; 0,1; 1,1]);
  Real p[3] = Rumoca.NeuralNetworks.softmax(logits);
end Scores;</pre>
<p>The scores are {1,2,3}. The probabilities are approximately {0.0900,0.2447,0.6652}.
They sum to one up to rounding. The same input appears in
<a href=\"modelica://Rumoca.Tests.NeuralTests\">NeuralTests</a>.</p>
<h4>Working with images</h4>
<p>Use Real arrays with axes in row, column and channel order.
<a href=\"modelica://Rumoca.NeuralNetworks.conv2DSame\">conv2DSame</a> adds input and output channel axes to its two spatial
kernel axes. <a href=\"modelica://Rumoca.NeuralNetworks.depthwiseConv2DSame\">depthwiseConv2DSame</a> uses a rank-three kernel with
one filter per input channel. Set the array dimensions when translating the model.</p>
<p>Both convolutions round each spatial extent up after division by the stride.
When padding is uneven, the bottom or right receives the extra zero (SAME_UPPER).
<a href=\"modelica://Rumoca.NeuralNetworks.maxPool2D\">maxPool2D</a> drops incomplete windows.</p>
<p>For a MobileNet block, follow depthwise filtering with a 1 by 1 convolution
to mix channels. For squeeze and excitation, use <a href=\"modelica://Rumoca.NeuralNetworks.globalAveragePool\">globalAveragePool</a>,
<a href=\"modelica://Rumoca.NeuralNetworks.dense\">dense</a>, <a href=\"modelica://Rumoca.NeuralNetworks.hardSigmoid\">hardSigmoid</a> and <a href=\"modelica://Rumoca.NeuralNetworks.scaleChannels\">scaleChannels</a>.
Fold inference batch normalization into the preceding weights and bias when
preparing parameters.</p>
<p>These operators evaluate supplied parameters. They need no external training
framework and provide no integer quantization or checkpoint importer. For a
sampling example with explicit inputs, load the Modelica Standard Library and see <a href=\"modelica://Rumoca.NeuralNetworks.Examples.Trellis2.SamplerCheck\">SamplerCheck</a>.</p>
</html>"));
end NeuralNetworks;
