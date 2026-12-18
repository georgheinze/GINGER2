# Creates GINGER2.lnk on the desktop and in the Start menu, pointing to ..\GINGER2.bat
$launcher = Split-Path -Parent (Split-Path -Parent $MyInvocation.MyCommand.Path)
$ws = New-Object -ComObject WScript.Shell
$targets = @([Environment]::GetFolderPath('Desktop'),
             (Join-Path ([Environment]::GetFolderPath('Programs')) ''))
foreach ($dir in $targets) {
  $lnk = $ws.CreateShortcut((Join-Path $dir 'GINGER2.lnk'))
  $lnk.TargetPath = Join-Path $launcher 'GINGER2.bat'
  $lnk.WorkingDirectory = $launcher
  $lnk.IconLocation = (Join-Path $launcher 'icons\GINGER2.ico') + ',0'
  $lnk.WindowStyle = 7    # console window starts minimised
  $lnk.Description = 'GINGER2: Guidance IN sample size for designing multiGroup ExpeRiments, Version 2'
  $lnk.Save()
  Write-Host "Shortcut created: $(Join-Path $dir 'GINGER2.lnk')"
}
