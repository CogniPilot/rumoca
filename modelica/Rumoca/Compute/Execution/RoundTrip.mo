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
  annotation(Documentation(info="<html>
<p>Supply host time and device time including launch in nanoseconds. Count only new uploads
and required downloads in bytes. With both counts zero, 90 ns on the host and 60 ns on the
device give a positive saving of 30 ns. Transfer costs can reverse that comparison.</p>
</html>"));
end RoundTrip;
