# check we can include/exclude correctly

. test.setup
tms server-enable community

tms install tms.biz.* xor-el.*

tms backup ./all.snapshot.zip -as-installed -exclude:tms.biz.echo -exclude:xor-el.crypto-lib-4-pascal
tms backup ./all.snapshot2.zip -as-installed -exclude:xor-el.hash-lib-4-pascal
tms backup ./all.snapshot3.zip -as-installed -exclude:tms.biz.bcl

tms uninstall *
tms restore ./all.snapshot.zip -test-offline -skip-register

$available = tms list-remote -json | ConvertFrom-Json -AsHashtable
#filter the entries of available that match tms.biz.*
$availablebiz = $available.GetEnumerator() | Where-Object { $_.Key -like "tms.biz.*" }
#filter the entries of available that match xor-el.*
$availablexor = $available.GetEnumerator() | Where-Object { $_.Key -like "xor-el.*" }



$installed = tms list -json | ConvertFrom-Json -AsHashtable
if ($installed.Count -ne $availablebiz.Count + $availablexor.Count - 2) {
    Write-Error "After restoring from snapshot, there should be $($availablebiz.Count + $availablexor.Count - 2) products installed, but there are $($installed.Count)."
}

if ($null -eq $installed["tms.biz.bcl"]) {
    Write-Error "After restoring from snapshot, tms.biz.bcl should be installed."
}
 
if ($null -ne $installed["tms.biz.echo"]) {
    Write-Error "After restoring from snapshot, tms.biz.echo should not be installed."
}

if ($null -eq $installed["xor-el.hash-lib-4-pascal"]) {
    Write-Error "After restoring from snapshot, xor-el.hash-lib-4-pascal should be installed."
}

if ($null -ne $installed["xor-el.crypto-lib-4-pascal"]) {
    Write-Error "After restoring from snapshot, xor-el.crypto-lib-4-pascal should not be installed."
}

tms uninstall *

$result = Invoke-WithExitCodeIgnored{tms restore ./all.snapshot2.zip -test-offline -skip-register} 
CheckTextHasString -Text "$result" -Message '*Offline mode, no connection to internet.*'

tms uninstall *
tms restore ./all.snapshot2.zip -skip-register 

tms uninstall *

$result = Invoke-WithExitCodeIgnored{tms restore ./all.snapshot3.zip -test-offline -skip-register} 
CheckTextHasString -Text "$result" -Message '*Offline mode, no connection to internet.*'

tms uninstall *
tms restore ./all.snapshot3.zip -skip-register
