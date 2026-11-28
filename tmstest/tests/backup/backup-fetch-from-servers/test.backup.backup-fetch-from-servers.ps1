#Check that if a dep is not in the backup, we try to fetch it from the server.

. test.setup
tms backup tms.snapshot.zip -include:tms.biz.aurelius -exclude:tms.biz.bcl
tms restore tms.snapshot.zip -skip-register

tms uninstall *

$lastAureliusVersion = (tms versions-remote tms.biz.aurelius -json | ConvertFrom-Json).psobject.Properties.Name | Select-Object -First 1
$lastBclVersion = (tms versions-remote tms.biz.bcl -json | ConvertFrom-Json).psobject.Properties.Name | Select-Object -First 1 

$previousAureliusVersion = (tms versions-remote tms.biz.aurelius -json | ConvertFrom-Json).psobject.Properties.Name | Select-Object -First 1 -Skip 1
$previousBclVersion = (tms versions-remote tms.biz.bcl -json | ConvertFrom-Json).psobject.Properties.Name | Select-Object -First 1 -Skip 1

tms backup tms.snapshot2.zip -include:tms.biz.aurelius:$previousAureliusVersion -include:tms.biz.bcl:$previousBclVersion
#remove any file matching tms.biz.bcl from the zip file backed up

$SnapshotFile = Join-Path -Path $PWD -ChildPath "tms.snapshot2.zip"
$zip = [System.IO.Compression.ZipFile]::Open($SnapshotFile, [System.IO.Compression.ZipArchiveMode]::Update)
$bcl = $zip.Entries | Where-Object { $_.FullName -like "*tms.biz.bcl*" }
foreach ($entry in $bcl) {
   $entry.Delete() 
}

$zip.Dispose()

tms restore tms.snapshot2.zip -skip-register -nobuild

$result = tms list -json -detailed | ConvertFrom-Json -AsHashtable

if ($result['tms.biz.bcl'].version -ne $previousBclVersion) {
    throw "bcl is at version $($result['tms.biz.bcl'].version) and should be at $($previousBclVersion)"
}

if ($result['tms.biz.aurelius'].version -ne $previousAureliusVersion) {
    throw "aurelius is at version $($result['tms.biz.aurelius'].version) and should be at $($previousAureliusVersion)"
}

tms restore tms.snapshot2.zip -skip-register -nobuild -latest
$result = tms list -json -detailed | ConvertFrom-Json -AsHashtable

if ($result['tms.biz.bcl'].version -ne $lastBclVersion) {
    throw "bcl is at version $($result['tms.biz.bcl'].version) and should be at $($lastBclVersion)"
}

#as aurelius is in the zip, we will get that version, even if not the latest
if ($result['tms.biz.aurelius'].version -ne $previousAureliusVersion) {
    throw "aurelius is at version $($result['tms.biz.aurelius'].version) and should be at $($previousAureliusVersion)"
}



