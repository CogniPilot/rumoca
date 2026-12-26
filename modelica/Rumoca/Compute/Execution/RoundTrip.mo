// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Execution;
model RoundTrip "Compare a host call against a device call at an explicit residence boundary"
  Rumoca.Compute.Hardware.Workstation machine;
  input Real hostNs "Time on the selected CPU cores";
  input Real deviceNs "Time on the selected GPU including kernel launch";
  input Real uploadBytes "New inputs absent from the device";
  input Real downloadBytes "New outputs required on the host";
  output Real inputNs;
  output Real outputNs;
  output Real offloadNs;
  output Real savingNs "Positive when executing on the accelerator is cheaper";
equation
  inputNs = transferTime(uploadBytes, machine.link.uploadNs, machine.link.uploadBytesPerNs);
  outputNs = transferTime(downloadBytes, machine.link.downloadNs, machine.link.downloadBytesPerNs);
  offloadNs = inputNs + deviceNs + outputNs;
  savingNs = hostNs - offloadNs;
end RoundTrip;
