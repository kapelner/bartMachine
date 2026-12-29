# get_nvidia_files.ps1 [-AcceptNvidiaLicense]: adds NVIDIA's two files to this package of bartMachine's GPU library, which does not work without them.
# get_nvidia_files.cmd starts it.
#
# They are NVIDIA's CUDA runtime and its mathematical functions for GPUs, under NVIDIA's license, so bartMachine does not distribute them. This script
# downloads them from NVIDIA once you have accepted that license, checks them, and puts them where the library looks. It needs nothing but Windows.
#
#   -AcceptNvidiaLicense   you have read NVIDIA's license and accept it: nothing is asked, as a script needs it
param([switch]$AcceptNvidiaLicense)
$ErrorActionPreference = 'Stop'
$cuda = '13.2.0'
$from = 'https://developer.download.nvidia.com/compute/cuda/redist'
$license = 'https://docs.nvidia.com/cuda/eula/index.html'
$runtimeArchive = 'cuda_cudart-windows-x86_64-13.2.51-archive'
$runtimeArchiveSha256 = '906b430b53e6396f7cbaa6874fbe7f9307a184e830b119a4ad3f58dc6e0165c6'
$runtimeSha256 = '7c50bf7f7398b5d1b654af19ff6a679988cf251cab677dbd8abac69fa1cce310'
$functionsArchive = 'libnvvm-windows-x86_64-13.2.51-archive'
$functionsArchiveSha256 = 'ef2a24cf40f9394e2f13df5a8a7315c65325103006a53692cd12b8c48431e372'
$functionsSha256 = '14bd94e2c346eaaeb08d5bc7353f05fb5c2287c3d0e55ebe8fd18a72ae396328'

function Fail($message) { [Console]::Error.WriteLine($message); exit 1 }

function Test-Sha256($file, $sha256) {
  if (-not [IO.File]::Exists($file)) { return $false }
  $algorithm = [Security.Cryptography.SHA256]::Create()
  $stream = [IO.File]::OpenRead($file)
  try { $found = [BitConverter]::ToString($algorithm.ComputeHash($stream)) } finally { $stream.Dispose(); $algorithm.Dispose() }
  return $found.Replace('-', '').ToLowerInvariant() -eq $sha256
}

$package = $PSScriptRoot
$runtime = Join-Path $package 'cudart64_13.dll'
$functions = Join-Path $package 'hipSYCL\ext\bitcode\ptx\libdevice.10.bc'
if (-not [IO.File]::Exists((Join-Path $package 'bartmachine_gpu.dll'))) { Fail "$package is not the package of the GPU library: this script must stay in its folder" }
if ((Test-Sha256 $runtime $runtimeSha256) -and (Test-Sha256 $functions $functionsSha256)) { Write-Host "NVIDIA's two files are here already."; exit 0 }

Write-Host @"
bartMachine can predict on NVIDIA's GPUs only with two files of NVIDIA's CUDA toolkit ${cuda}:

    cudart64_13.dll                                the CUDA runtime
    hipSYCL\ext\bitcode\ptx\libdevice.10.bc        mathematical functions for GPUs

They belong to NVIDIA and are not under bartMachine's license. You get them from NVIDIA (about 58 MB to download), under NVIDIA's license:

    $license

Please read it. Among other things, it limits the use to systems with NVIDIA GPUs and restricts passing the files on, so do not share this folder
with them in it. bartMachine is not sponsored or endorsed by NVIDIA.

"@
if (-not $AcceptNvidiaLicense) {
  if ([Console]::IsInputRedirected) { Fail "Nobody can be asked here. If you accept NVIDIA's license, run it with -AcceptNvidiaLicense" }
  $answer = Read-Host "Do you accept NVIDIA's license? Type yes to download the files"
  if ($answer -ne 'yes') { Fail 'Nothing was downloaded.' }
}

$curl = Join-Path $env:SystemRoot 'System32\curl.exe'
if (-not [IO.File]::Exists($curl)) { Fail "$curl is needed, which Windows 10 has since version 1803" }
$work = Join-Path $package ('.nvidia.' + [Guid]::NewGuid().ToString('N'))
try { [void][IO.Directory]::CreateDirectory($work) } catch { Fail "$package cannot be written to: $($_.Exception.Message)" }

# Goes on where a broken connection stopped, until 10 tries in a row bring nothing
function Get-Archive($folder, $archive, $sha256) {
  $url = "$from/$folder/windows-x86_64/$archive.zip"
  $file = Join-Path $work "$archive.zip"
  Write-Host $url
  $try = 0; $size = 0
  while ($true) {
    & $curl -fL --progress-bar --connect-timeout 30 --speed-limit 1000 --speed-time 30 -C - -o $file $url
    if ($LASTEXITCODE -eq 0) { break }
    $now = 0; if ([IO.File]::Exists($file)) { $now = (New-Object IO.FileInfo $file).Length }
    if ($now -gt $size) { $try = 0; $size = $now } else { $try++ }
    if ($try -ge 10) { throw "$url could not be downloaded. Nothing was changed" }
    Start-Sleep -Seconds 2
  }
  if (-not (Test-Sha256 $file $sha256)) { throw "$archive.zip is not the file that was expected. Nothing was changed" }
  return $file
}

function Expand-One($file, $entry, $to) {
  $zip = [IO.Compression.ZipFile]::OpenRead($file)
  try {
    $found = $zip.GetEntry($entry)
    if ($null -eq $found) { throw "$file does not have $entry. Nothing was changed" }
    [IO.Compression.ZipFileExtensions]::ExtractToFile($found, $to)
  } finally { $zip.Dispose() }
}

$problem = $null
try {
  Add-Type -AssemblyName System.IO.Compression.FileSystem
  $newRuntime = Join-Path $work 'runtime'; $newFunctions = Join-Path $work 'functions'; $newLicense = Join-Path $work 'license'
  $file = Get-Archive 'cuda_cudart' $runtimeArchive $runtimeArchiveSha256
  Expand-One $file "$runtimeArchive/bin/x64/cudart64_13.dll" $newRuntime
  Expand-One $file "$runtimeArchive/LICENSE" $newLicense
  $file = Get-Archive 'libnvvm' $functionsArchive $functionsArchiveSha256
  Expand-One $file "$functionsArchive/nvvm/libdevice/libdevice.10.bc" $newFunctions
  if (-not ((Test-Sha256 $newRuntime $runtimeSha256) -and (Test-Sha256 $newFunctions $functionsSha256))) { throw "NVIDIA's archives could not be unpacked. Nothing was changed" }
  [void][IO.Directory]::CreateDirectory((Split-Path $functions)); [void][IO.Directory]::CreateDirectory((Join-Path $package 'licenses'))
  [IO.File]::Copy($newLicense, (Join-Path $package 'licenses\NVIDIA-CUDA-EULA.txt'), $true)
  [IO.File]::Copy($newFunctions, $functions, $true)
  [IO.File]::Copy($newRuntime, $runtime, $true)
} catch { $problem = $_.Exception.Message } finally { Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue }
if ($problem) { Fail $problem }
Write-Host "Done: NVIDIA's two files are in place, and their license is licenses\NVIDIA-CUDA-EULA.txt."
