// SPDX-License-Identifier: Apache-2.0
// Network architecture derived from the Apache-2.0 SONIC 089 A3-fast checkpoint.
// https://huggingface.co/sonic-for-a3/sonic
within Rumoca.ReinforcementLearning;
package SonicNetwork "SONIC 089 A3-fast inference with externally supplied checkpoint tensors"
  import Rumoca.NeuralNetworks.dense;

  record Weights "Each matrix has one row per output channel"
    Real encoderInput[2048,640], encoderInputBias[2048];
    Real encoderWide[1024,2048], encoderWideBias[1024];
    Real encoderMiddle[512,1024], encoderMiddleBias[512];
    Real encoderNarrow[512,512], encoderNarrowBias[512];
    Real encoderToken[64,512], encoderTokenBias[64];
    Real decoderInput[2048,994], decoderInputBias[2048];
    Real decoderWide[2048,2048], decoderWideBias[2048];
    Real decoderMiddle[1024,2048], decoderMiddleBias[1024];
    Real decoderHidden[1024,1024], decoderHiddenBias[1024];
    Real decoderNarrow[512,1024], decoderNarrowBias[512];
    Real decoderFinal[512,512], decoderFinalBias[512];
    Real decoderAction[29,512], decoderActionBias[29];
  end Weights;

  function siluValue "SiLU activation of one channel"
    input Real x;
    output Real y;
  algorithm
    y:=x/(1+exp(-x));
  end siluValue;

  function silu "Elementwise SiLU activation"
    input Real x[:];
    output Real y[size(x,1)];
  algorithm
    y:={siluValue(x[i]) for i in 1:size(x,1)};
  end silu;

  function interleaveReference "Pack the 089 encoder input in lookahead-frame order"
    input Real reference[640];
    output Real encoderInput[640];
  algorithm
    for frame in 1:10 loop
      encoderInput[64*(frame-1)+1:64*(frame-1)+58]:=reference[58*(frame-1)+1:58*frame];
      encoderInput[64*(frame-1)+59:64*frame]:=reference[580+6*(frame-1)+1:580+6*frame];
    end for;
  end interleaveReference;

  function quantizeValue "Apply the checkpoint quantizer with ONNX half-to-even rounding"
    input Real encoded;
    output Real token;
  protected
    Real value;
    Real base;
    Real fraction;
  algorithm
    value:=15.515501022338867*tanh(encoded+0.03223699703812599)-0.5;
    base:=floor(value);
    fraction:=value-base;
    token:=(base + (if fraction > 0.5 or (fraction == 0.5 and base-2*floor(base/2) == 1)
      then 1 else 0))/16;
  end quantizeValue;

  function quantize "Quantize the encoder channels independently"
    input Real encoded[64];
    output Real token[64];
  algorithm
    token:={quantizeValue(encoded[i]) for i in 1:64};
  end quantize;

  model DenseRow "Stateless row kernel for deploying the shared affine and SiLU operations"
    parameter Integer width(min=1)=2048;
    input Real features[width]=zeros(width);
    input Real weights[width]=zeros(width);
    input Real bias=0;
    output Real linear[1];
    output Real activated[1];
  equation
    linear=dense(features,{weights},{bias});
    activated=silu(linear);
  end DenseRow;

  model TokenTransform "Stateless operations at the encoder and quantizer boundaries"
    input Real reference[640]=zeros(640);
    input Real encoded[64]=zeros(64);
    output Real packed[640];
    output Real token[64];
  equation
    packed=interleaveReference(reference);
    token=quantize(encoded);
  end TokenTransform;

  function infer "Evaluate the checkpoint encoder, quantizer, and action decoder"
    input Real observation[1570];
    input Weights weights;
    output Real action[29] "Raw policy action in training joint order";
  protected
    Real e1[2048], e2[1024], e3[512], e4[512], token[64];
    Real d1[2048], d2[2048], d3[1024], d4[1024], d5[512], d6[512];
  algorithm
    e1:=silu(dense(interleaveReference(observation[1:640]),weights.encoderInput,weights.encoderInputBias));
    e2:=silu(dense(e1,weights.encoderWide,weights.encoderWideBias));
    e3:=silu(dense(e2,weights.encoderMiddle,weights.encoderMiddleBias));
    e4:=silu(dense(e3,weights.encoderNarrow,weights.encoderNarrowBias));
    token:=quantize(dense(e4,weights.encoderToken,weights.encoderTokenBias));
    d1:=silu(dense(cat(1,token,observation[641:1570]),weights.decoderInput,weights.decoderInputBias));
    d2:=silu(dense(d1,weights.decoderWide,weights.decoderWideBias));
    d3:=silu(dense(d2,weights.decoderMiddle,weights.decoderMiddleBias));
    d4:=silu(dense(d3,weights.decoderHidden,weights.decoderHiddenBias));
    d5:=silu(dense(d4,weights.decoderNarrow,weights.decoderNarrowBias));
    d6:=silu(dense(d5,weights.decoderFinal,weights.decoderFinalBias));
    action:=dense(d6,weights.decoderAction,weights.decoderActionBias);
  end infer;
  annotation(Documentation(info="<html>
<p>Supply the checkpoint arrays through the Weights record. Matrix rows correspond to output
channels. Keep the reference frames in the order expected by <code>interleaveReference</code>.
The package evaluates a policy from those arrays and does not train or download weights.</p>
</html>"));
end SonicNetwork;
