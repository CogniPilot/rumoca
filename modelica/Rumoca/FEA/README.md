# Finite element analysis

`Rumoca.FEA.cantilever` computes the static response of a clamped Euler–Bernoulli beam under piecewise uniform transverse loading and a tip force. It takes each element's length and bending stiffness and returns nodal displacement and rotation along with each element's inboard bending moment. [Euler–Bernoulli beam elements](https://teachbooks.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html)

The [ACA01 benchmark](../../../infra/modelica_models/tools/fea_bench/README.md) checks Rumoca against the published OpenJFEM SOL 101 decks on four meshes. It includes a pinned Julia environment, exact input revisions, numerical results and cold and warm CPU timings. Use the [interactive ACA01 example](../../../docs/user-guide/src/fea/aca01.md) to change the tip load and inspect the deformed shape.
