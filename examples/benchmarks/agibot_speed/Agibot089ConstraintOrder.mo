// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
model Agibot089ConstraintOrder "Arithmetic for the primary keys of canonical constraint rows"
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;

  input Integer count = 0;
  input Integer used = 0;
  input Integer capacity = 0;
  input Integer dimension = 1;
  input Integer row = 1;
  input Integer preceding = 0;
  output Integer rows;
  output Integer contactRows;
  output Integer previous;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    rows = ContactRows.rowsWithinCapacity(sample(count), sample(used), sample(capacity));
    contactRows = ContactRows.pyramidalRowCount(sample(dimension));
    previous = ContactRows.previousGroupRow(sample(row), sample(preceding));
  end when;
end Agibot089ConstraintOrder;
