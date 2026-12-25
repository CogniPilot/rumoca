# Append the running compiler and linker processes to a CSV file every 15
# seconds, for at most three hours: the time, process, memory in bytes, CPU time
# in 100 ns units and, for rustc, the crate and whether it builds its tests.
param([Parameter(Mandatory)][string]$Output)
$names = "Name='rustc.exe' OR Name='link.exe' OR Name='rust-lld.exe' OR Name='lld-link.exe'"
foreach ($sample in 1..720) {
  $time = Get-Date -Format o
  Get-CimInstance Win32_Process -Filter $names | Select-Object @{ n = 'Time'; e = { $time } },
    ProcessId, ParentProcessId, Name, WorkingSetSize, KernelModeTime, UserModeTime,
    @{ n = 'Crate'; e = { if ($_.CommandLine -match '--crate-name (\S+)') { $Matches[1] } } },
    @{ n = 'Test'; e = { $_.CommandLine -match ' --test( |$)' } } |
    Export-Csv -Append -Path $Output
  Start-Sleep -Seconds 15
}
