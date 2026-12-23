// SPDX-License-Identifier: Apache-2.0
// Adapts MuJoCo Warp 4.1.0's sparse row dot from mujoco_warp/_src/solver.py.
// Copyright 2025 The Newton Developers
model Agibot089JacobianRow "Sparse Newton row product in stored column order"
  function evaluate
    input Real coefficient[61];
    input Real vectorValue[61];
    input Integer entries;
    input Real reference;
    input Boolean subtractReference;
    output Real product;
  algorithm
    product := 0;
    for j in 1:61 loop
      if j > entries then
        break;
      end if;
      product := Rumoca.MathUtilities.fusedMultiplyAdd(coefficient[j], vectorValue[j], product);
    end for;
    if subtractReference then
      product := product - reference;
    end if;
  end evaluate;

  input Real coefficient[61] = zeros(61);
  input Real vectorValue[61] = zeros(61);
  input Integer entries = 0;
  input Real reference = 0;
  input Boolean subtractReference = false;
  output Real product;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    product = evaluate(sample(coefficient), sample(vectorValue), sample(entries),
      sample(reference), sample(subtractReference));
  end when;
end Agibot089JacobianRow;
