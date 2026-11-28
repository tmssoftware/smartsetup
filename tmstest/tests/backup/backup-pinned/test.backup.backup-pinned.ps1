# check pinned products are restored correctly

. test.setup
tms server-enable community
tms fetch tms.biz.echo xor-el.*
tms pin *
tms unpin tms.biz.aurelius
tms unpin xor-el.simple-base-lib-4-pascal
tms backup test.snapshot.zip -as-installed

tms uninstall *
tms restore test.snapshot.zip -test-offline -skip-register -include:tms.biz.echo -include:xor-el.crypto-lib-4-pascal -nobuild


$result = tms list -json | ConvertFrom-Json -AsHashtable
foreach ($product in $result.GetEnumerator()) {
    if ($product.Key -eq "tms.biz.aurelius" -or $product.Key -eq "xor-el.simple-base-lib-4-pascal") {
        if ($product.Value.pinned -ne $false) {
            Write-Error "Product $($product.Key) should not be pinned, but it is."
        }
    } else {
        if ($product.Value.pinned -ne $true) {
            Write-Error "Product $($product.Key) should be pinned, but it is not."
        }
    }    
}

if (-not $result.Contains("xor-el.crypto-lib-4-pascal")) {throw "xor-el.crypto-lib-4-pascal was not installed"}
if (-not $result.Contains("tms.biz.aurelius")) {throw "aurelius was not installed"}