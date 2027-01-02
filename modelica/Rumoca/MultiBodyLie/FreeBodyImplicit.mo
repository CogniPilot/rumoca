// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Gyroscopic block adapted from NablaEngine 1.0.5 forest_engine/free_gyro.py
// Copyright 2026 The NablaEngine Authors, https://github.com/sailab-ai/NablaEngine
within Rumoca.MultiBodyLie;
package FreeBodyImplicit "Velocity derivative of the bias of a free body in mixed coordinates"
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import vectorProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function crossMatrix
    input Real v[3];
    output Real matrixOut[3,3];
  algorithm
    matrixOut := [0.0,-v[3],v[2]; v[3],0.0,-v[1]; -v[2],v[1],0.0];
  end crossMatrix;

  function velocityColumns "Rotation times the kinematic term K, and the angular bias derivative C"
    input Real rotation[3,3], omega[3], mass, center[3], inertia[3,3];
    output Real columns[6,3];
  protected
    Real ws, K[3,3], C[3,3], spin[3], crossTerm[3], transport[3,3], offset[3,3];
  algorithm
    ws := dot3(omega,center);
    offset := crossMatrix(vectorProduct(omega,center));
    for i in 1:3 loop
      for j in 1:3 loop
        if i == j then
          K[i,j] := if i == 2 then center[i]*omega[j]-ws else fma(center[i],omega[j],-ws);
        elseif j == mod(i,3)+1 then
          K[i,j] := center[i]*omega[j]+offset[i,j];
        else
          K[i,j] := fma(center[i],omega[j],offset[i,j]);
        end if;
      end for;
    end for;
    // The symmetric inertia shares off-diagonal products between I*w and
    // [w]x*I. Preserve where those products round in the binary32 solve.
    spin[1] := fma(inertia[1,1],omega[1],inertia[1,2]*omega[2])+inertia[1,3]*omega[3];
    spin[2] := fma(inertia[2,2],omega[2],inertia[2,1]*omega[1])+inertia[2,3]*omega[3];
    spin[3] := fma(inertia[3,3],omega[3],inertia[3,1]*omega[1]+inertia[3,2]*omega[2]);
    for j in 1:3 loop
      transport[:,j] := vectorProduct(omega,inertia[:,j]);
    end for;
    transport[1,2] := fma(-omega[3],inertia[2,2],omega[2]*inertia[3,2]);
    transport[2,2] := fma(-omega[1],inertia[3,2],omega[3]*inertia[1,2]);
    transport[2,3] := fma(-omega[1],inertia[3,3],omega[3]*inertia[1,3]);
    transport[3,1] := fma(-omega[2],inertia[1,1],omega[1]*inertia[2,1]);
    for j in 1:3 loop
      crossTerm := vectorProduct(center,K[:,j]);
      for i in 1:3 loop
        C[i,j] := fma(-mass,crossTerm[i],transport[i,j]);
        columns[i,j] := dot3(rotation[i,:],K[:,j]);
      end for;
    end for;
    columns[4:6,:] := C-crossMatrix(spin);
  end velocityColumns;

  function systemMatrix "Augment a symmetric mass plus damping block with the implicit velocity derivative"
    input Real rotation[3,3], omega[3], lower[21];
    input Real mass, center[3], inertia[3,3], step;
    output Real A[6,6];
  protected
    Real columns[6,3];
  algorithm
    for i in 1:6 loop
      for j in 1:6 loop
        A[i,j] := lower[div(max(i,j)*(max(i,j)-1),2)+min(i,j)];
      end for;
    end for;
    columns := velocityColumns(rotation,omega,mass,center,inertia);
    for i in 1:6 loop
      for j in 1:3 loop
        A[i,j+3] := fma(if i <= 3 then -step*mass else step,columns[i,j],A[i,j+3]);
      end for;
    end for;
  end systemMatrix;

  function reducedCovector "Right hand side for the symmetric solve after a rank-three velocity correction"
    input Real columns[6,3] "Unscaled R*K and C";
    input Real lower[21] "Packed Cholesky factor before adding the velocity derivative";
    input Real seed[6], mass, step;
    output Real rhs[6];
  protected
    Real z[6,3], B[3,3], r[3], cofactors[3,3], inverse;
  algorithm
    // Z = Q0^(-1) (h G). Only the last three columns of G are nonzero.
    z := cat(1,(-step*mass)*columns[1:3,:],step*columns[4:6,:]);
    for j in 1:3 loop
      for i in 1:6 loop
        for k in 1:i-1 loop
          z[i,j] := fma(-lower[div(i*(i-1),2)+k],z[k,j],z[i,j]);
        end for;
        z[i,j] := z[i,j]/lower[div(i*(i+1),2)];
      end for;
      for i in 6:-1:1 loop
        for k in 6:-1:i+1 loop
          z[i,j] := fma(-lower[div(k*(k-1),2)+i],z[k,j],z[i,j]);
        end for;
        z[i,j] := z[i,j]/lower[div(i*(i+1),2)];
      end for;
    end for;
    // Solve (I + Z)' rhs = seed on the angular block. The product
    // Q0^(-1) rhs is the covector of the full nonsymmetric system.
    B := identity(3)+transpose(z[4:6,:]);
    for j in 1:3 loop
      r[j] := seed[j+3]-dot3(z[1:3,j],seed[1:3]);
    end for;
    cofactors[1,:] := vectorProduct(B[2,:],B[3,:]);
    cofactors[2,:] := vectorProduct(B[3,:],B[1,:]);
    cofactors[3,:] := vectorProduct(B[1,:],B[2,:]);
    inverse := 1/dot3(B[1,:],cofactors[1,:]);
    rhs[1:3] := seed[1:3];
    for i in 1:3 loop
      rhs[i+3] := dot3(r,cofactors[:,i])*inverse;
    end for;
  end reducedCovector;

  function gyroLoad "Derivative of -h y' G a in local rotation and angular velocity coordinates"
    input Real omega[3], mass, center[3], inertia[3,3], step;
    input Real directions[9] "Advanced angular acceleration, body-frame linear and angular covectors";
    input Real moment[3] = zeros(3) "Rotation covector before the gyroscopic contribution";
    input Real rate[3] = zeros(3) "Angular velocity covector before the gyroscopic contribution";
    output Real load[6];
  protected
    Real torque[3], ka[3], a[3], u[3], y[3], columns[6,3], axis[3], g;
  algorithm
    a := directions[1:3];
    u := directions[4:6];
    y := directions[7:9];
    // Both K and C are linear in the angular velocity, so these three
    // directional evaluations give the exact derivatives at every spin.
    for k in 1:3 loop
      axis := zeros(3);
      axis[k] := 1.0;
      columns := velocityColumns(identity(3),axis,mass,center,inertia);
      g := 0.0;
      for i in 1:3 loop
        g := g+fma(y[i],dot3(columns[3+i,:],a),(-mass*u[i])*dot3(columns[i,:],a));
      end for;
      load[3+k] := fma(-step,g,rate[k]);
    end for;
    columns := velocityColumns(identity(3),omega,mass,center,inertia);
    for i in 1:3 loop
      ka[i] := dot3(columns[i,:],a);
    end for;
    torque := vectorProduct(ka,u);
    for k in 1:3 loop
      load[k] := fma(step*mass,torque[k],moment[k]);
    end for;
  end gyroLoad;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.MultiBodyLie.FreeBodyImplicit.systemMatrix\">systemMatrix</a>
builds a six-dimensional linear system for a velocity update. Supply the 21
lower-triangle entries of the symmetric mass and damping block. The velocity-dependent
term uses the body's angular velocity, centre offset and inertia. Keep the full
returned matrix when solving the system.</p>
</html>"));
end FreeBodyImplicit;
