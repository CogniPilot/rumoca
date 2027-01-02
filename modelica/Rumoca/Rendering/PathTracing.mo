// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package PathTracing "Reference Monte Carlo light transport"
  protected function cosineDirection
    input Real normal[3] "Unit surface normal";
    input Real sample[2] "Independent uniform variates in [0,1)";
    output Real direction[3];
  protected
    Real tangent[3];
    Real bitangent[3];
    Real angle;
    Real radius;
  algorithm
    tangent := cross(if abs(normal[3]) < 0.9 then {0,0,1} else {1,0,0},normal);
    tangent := tangent/sqrt(tangent*tangent);
    bitangent := cross(normal,tangent);
    angle := 2*Modelica.Constants.pi*sample[2];
    radius := sqrt(sample[1]);
    direction := radius*(cos(angle)*tangent+sin(angle)*bitangent)+sqrt(1-sample[1])*normal;
  end cosineDirection;

  public function diffusePath "One sample of diffuse light transport through a scene of spheres"
    input Real eye[3] "ENU ray origin in metres";
    input Real ray[3] "Unit ray direction in ENU";
    input Real center[:,3] "Sphere centres";
    input Real radius[size(center,1)] "Positive radii";
    input Real albedo[size(center,1),3] "Linear diffuse reflectance";
    input Real sky[3] "Constant environment radiance";
    input Real samples[:,2] "Cosine hemisphere samples, one row per allowed bounce";
    output Real radiance[3] "Linear RGB from this path";
    output Integer bounces "Number of scattering events";
  protected
    constant Real epsilon=1e-6;
    Integer nearest;
    Real point[3];
    Real direction[3];
    Real normal[3];
    Real throughput[3];
    Real offset[3];
    Real projection;
    Real discriminant;
    Real distance;
    Real depth;
  algorithm
    point := eye;
    direction := ray;
    bounces := 0;
    radiance := zeros(3);
    throughput := ones(3);
    for i in 0:size(samples,1) loop
      nearest := 0;
      depth := 1e30;
      for j in 1:size(center,1) loop
        offset := point-center[j,:];
        projection := offset*direction;
        discriminant := projection^2-offset*offset+radius[j]^2;
        if discriminant >= 0 then
          distance := -projection-sqrt(discriminant);
          if distance <= epsilon then
            distance := -projection+sqrt(discriminant);
          end if;
          if distance > epsilon and distance < depth then
            depth := distance;
            nearest := j;
          end if;
        end if;
      end for;
      if nearest == 0 then
        radiance := throughput .* sky;
        break;
      elseif i == size(samples,1) then
        break;
      end if;
      point := point+depth*direction;
      normal := (point-center[nearest,:])/radius[nearest];
      // Faces seen from inside use the inward hemisphere.
      if normal*direction > 0 then
        normal := -normal;
      end if;
      point := point+epsilon*normal;
      direction := cosineDirection(normal,samples[i+1,:]);
      // With cosine-weighted Lambertian sampling, the BSDF times cosine over
      // sampling density is the albedo. No separate cosine factor is needed.
      throughput := throughput .* albedo[nearest,:];
      bounces := bounces+1;
    end for;
    annotation(Documentation(info="<html>
<p>Average samples over a pixel footprint and draw independent uniform pairs for
each bounce. Emission comes from a constant environment. The maximum path length
follows the supplied sample count, which caps compute and truncates light transport.
The reference evaluates diffuse transport with hard sphere visibility. Visibility
derivatives, triangle acceleration, and direct sampling of finite emitters require
separate algorithms.</p>
</html>"));
  end diffusePath;
  annotation(Documentation(info="<html>
<p>Trace one unit ray from an eye position in metres with
<a href=\"modelica://Rumoca.Rendering.PathTracing.diffusePath\">diffusePath</a>. Each sphere
needs a three-coordinate centre, positive radius and linear RGB reflectance. Average
independent paths in linear RGB before applying a display transform.</p>
</html>"));
end PathTracing;
