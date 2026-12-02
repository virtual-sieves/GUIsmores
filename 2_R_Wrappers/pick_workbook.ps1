# Opens a file picker for the input workbook and writes the chosen path to the file given as argument 1.
# Writes nothing if the user cancels.
param([string]$OutFile)
Add-Type -AssemblyName System.Windows.Forms
$dlg = New-Object System.Windows.Forms.OpenFileDialog
$dlg.Title = 'Choose the input workbook (.xlsx)'
$dlg.Filter = 'Excel workbook (*.xlsx)|*.xlsx'
$root = Split-Path -Parent $PSScriptRoot
$start = Join-Path $root 'My_Runs'
if (-not (Test-Path $start)) { $start = Join-Path $root '1_Input_Contract' }
if (Test-Path $start) { $dlg.InitialDirectory = $start } else { $dlg.InitialDirectory = [Environment]::GetFolderPath('MyDocuments') }
if ($dlg.ShowDialog() -eq [System.Windows.Forms.DialogResult]::OK) {
  [System.IO.File]::WriteAllText($OutFile, $dlg.FileName, [System.Text.Encoding]::Default)
}
