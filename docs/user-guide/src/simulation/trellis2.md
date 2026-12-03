# TRELLIS.2 image to 3D

TRELLIS.2 generates a textured 3D object from a single photograph. Try the potted flowers to see how the model fills in the backs of overlapping leaves. The jeweled crown makes a useful second subject because the gaps between its points should remain open when you rotate the mesh.

<a href="../assets/trellis2/flowers.webp"><img src="../assets/trellis2/flowers.webp" width="160" alt="Open the potted flowers example"></a>
<a href="../assets/trellis2/crown.webp"><img src="../assets/trellis2/crown.webp" width="160" alt="Open the jeweled crown example"></a>

To try the full image-to-mesh pipeline online, open either image above, save it, then upload it to the Microsoft demo and select **Generate GLB**. The demo processes the uploaded image on its server. The Rumoca sampler below runs directly in this page. [Microsoft TRELLIS.2 demo](https://huggingface.co/spaces/microsoft/TRELLIS.2)

## Run a sampling step in Rumoca

The denoiser predicts a velocity for each element of a latent tensor. The sampler uses that velocity to move the latent from one noise level to the next. With classifier-free guidance it combines a prediction conditioned on the image with an unconditional prediction. Expressing this update as a Modelica function lets a robot simulation use the same equations as an inference backend.

Select **Simulate** to run the example with a two-by-two latent. The intermediate noise level is 0.75. The first element after the guided step is 0.25. Change the guidance strength from 2 to 1 and simulate again. The same element becomes 0.5 because the update uses the image-conditioned velocity of 2 over a time increment of −0.25.

```modelica,interactive
model TrellisSamplingExample
{{#include ../../../../modelica/Rumoca/NeuralNetworks/Examples/Trellis2/flowTime.mo:2:}}
{{#include ../../../../modelica/Rumoca/NeuralNetworks/Examples/Trellis2/guidedEulerStep.mo:2:}}
  parameter Real guidance = 2;
  parameter Real latent[2,2] = [1,2;3,4];
  parameter Real conditioned[2,2] = [2,3;4,5];
  parameter Real unconditioned[2,2] = [1,1;1,1];
  output Real midpoint;
  output Real nextLatent[2,2];
equation
  midpoint = flowTime(1, 2, 3);
  nextLatent = guidedEulerStep(latent, conditioned, unconditioned,
    1, midpoint, guidance, 0, {0.6,1});
  annotation(experiment(StopTime=1, Interval=0.1));
end TrellisSamplingExample;
```

## Weights and hardware

The numerical example above uses fixed inputs and needs no checkpoints. Running the complete 512-resolution Rumoca pipeline locally requires hardware WebGPU and approximately **11.01 GB of browser storage** for the image encoder and generation checkpoints. The tested GPU was an RTX 3090 with 24 GB of VRAM. Peak GPU memory depends on the generated shape. Microsoft distributes the TRELLIS.2 weights, and Meta handles access requests for the DINOv3 image encoder. [TRELLIS.2-4B weights](https://huggingface.co/microsoft/TRELLIS.2-4B) · [Request DINOv3 access](https://huggingface.co/facebook/dinov3-vitl16-pretrain-lvd1689m)

The two example images are from Microsoft's TRELLIS.2 gallery and are distributed under its MIT license. [Original gallery](https://github.com/microsoft/TRELLIS.2/tree/75fbf0183001ed9876c8dbb35de6b68552ee08bd/assets/example_image) · [License](../assets/trellis2/LICENSE)
