// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Gyroscopic block adapted from NablaEngine 1.0.5 forest_engine/free_gyro.py
// Copyright 2026 The NablaEngine Authors, https://github.com/sailab-ai/NablaEngine
within Rumoca.MultiBodyLie;
package FreeBodyImplicit "Velocity derivative of the bias of a free body in mixed coordinates"
  import R = Rumoca.MultiBodyLie.RootFrame;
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
    ws := R.dot3(omega,center);
    offset := crossMatrix(R.vectorProduct(omega,center));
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
      transport[:,j] := R.vectorProduct(omega,inertia[:,j]);
    end for;
    transport[1,2] := fma(-omega[3],inertia[2,2],omega[2]*inertia[3,2]);
    transport[2,2] := fma(-omega[1],inertia[3,2],omega[3]*inertia[1,2]);
    transport[2,3] := fma(-omega[1],inertia[3,3],omega[3]*inertia[1,3]);
    transport[3,1] := fma(-omega[2],inertia[1,1],omega[1]*inertia[2,1]);
    for j in 1:3 loop
      crossTerm := R.vectorProduct(center,K[:,j]);
      for i in 1:3 loop
        C[i,j] := fma(-mass,crossTerm[i],transport[i,j]);
        columns[i,j] := R.dot3(rotation[i,:],K[:,j]);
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
end FreeBodyImplicit;
