// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
model HistoryAddress "Expose the replay address calculation for offline scheduling"
  input Integer rows(min=1) = 1;
  input Integer frames(min=1) = 1;
  input Integer slot(min=0) = 0;
  input Integer frame(min=0) = 0;
  input Integer age(min=0) = 0;
  input Boolean newestFirst = false;
  output Integer successor;
  output Integer source;
  output Integer lag;
equation
  (successor,source,lag) = ReplayHistory.address(rows,frames,slot,frame,age,newestFirst);
end HistoryAddress;
