param($f,$share,$flag,$go)
$h=[IO.File]::Open($f,'Open','Read',[IO.FileShare]::$share); New-Item $flag -ItemType File | Out-Null
$t=Get-Date; while(-not (Test-Path $go) -and ((Get-Date)-$t).TotalSeconds -lt 180){Start-Sleep -Milliseconds 100}; $h.Close()
