# run-windows.ps1 [EXE folder] [OUT folder]: the same programs on Windows; one text file each, as tools/run-kit.sh writes.
# Each program works in a new folder of its own under OUT\work; nothing is deleted here.
param([string]$exe = "$PSScriptRoot\exe", [string]$out = "$PSScriptRoot\win", [int]$limit = 60)
$work = Join-Path $out "work"; New-Item -ItemType Directory -Force $work | Out-Null
foreach ($p in Get-ChildItem "$exe\*.exe") {
  $n = $p.BaseName; $w = Join-Path $work ($n + "_" + [guid]::NewGuid().ToString("N").Substring(0, 8)); New-Item -ItemType Directory $w | Out-Null
  Copy-Item $p.FullName $w; Copy-Item "$exe\$n-*.dll" $w; $f = Join-Path $out "$n.txt"; [IO.File]::WriteAllText($f, "")
  $script:c = 0
  function One([string]$a) { $script:c++; $o = Join-Path $work "$n.$($script:c).out"; $s = @{ FilePath = "$w\$n.exe"; WorkingDirectory = $w; NoNewWindow = $true; PassThru = $true; RedirectStandardOutput = $o; RedirectStandardError = "$o.err" }
    if ($a -ne "") { $s.ArgumentList = $a }; $q = Start-Process @s; $h = $q.Handle
    if (-not $q.WaitForExit($limit * 1000)) { $q.Kill(); $q.WaitForExit(); $r = 124 } else { $r = $q.ExitCode }
    return @($r, [IO.File]::ReadAllText($o)) }
  $k = @((One "")[1] -split "`r`n" | Where-Object { $_ -match '^\d+ ' }).Count
  for ($i = 0; $i -lt $k; $i++) { $r = One "$i"; [IO.File]::AppendAllText($f, $r[1]); if ($r[0] -ne 0) { [IO.File]::AppendAllText($f, "## exit $($r[0]) in group $i`r`n") } }
  Write-Output "$n $k" }
