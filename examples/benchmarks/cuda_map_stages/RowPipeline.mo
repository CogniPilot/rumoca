// SPDX-License-Identifier: Apache-2.0
model RowPipeline "Independent row products followed by a pointwise response"
  function rowProducts
    input Real source[:, 2];
    output Real rows[size(source, 1)];
  algorithm
    rows := {2 * source[i, 1] + source[i, 2] for i in 1:size(source, 1)};
  end rowProducts;

  function response
    input Real rows[:];
    input Real source[size(rows, 1), 2];
    output Real result[size(rows, 1)];
  algorithm
    result := {rows[i] * rows[i] - source[i, 1] for i in 1:size(rows, 1)};
  end response;

  function evaluate
    input Real source[:, 2];
    output Real result[size(source, 1)];
  algorithm
    result := response(rowProducts(source),source);
  end evaluate;

  input Real x[64, 2] = zeros(64, 2);
  output Real y[64] = evaluate(x);
end RowPipeline;
