within Rumoca.Rendering;
model ParticleCoverage "Opacity of a billboard after sampling the shared atlas"
  input Real alpha, strength;
  output Real opacity;
equation
  opacity=alpha*strength;
end ParticleCoverage;
