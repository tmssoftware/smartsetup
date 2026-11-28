# Check that if I restore only a product from a backup, the dependencies are restored too, even if not specified.
. test.setup

#should include all dependencies.
tms backup test.zip -include:tms.biz.sphinx

tms restore test.zip -test-offline -skip-register -include:tms.biz.aurelius

$result = tms list -json | ConvertFrom-Json -AsHashtable
if ($result.Count -ne 2) {
    Write-Error "After restoring from snapshot, there should be 2 products installed, but there are $($result.Count)."
}