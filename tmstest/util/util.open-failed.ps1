if (-not $tmsTestRootDir) {
    Write-Error "The variable 'tmsTestRootDir' is not set. You need to setup the environment, see $(Join-Path (Split-Path $PSScriptRoot -Parent) 'README.md')."
    exit 1
}

$runDir = Join-Path $tmsTestRootDir "tmp-run"
$failedDir = Join-Path $tmsTestRootDir "tmp-failed"

New-Item -ItemType Directory -Force -Path $failedDir | Out-Null

# Remove links from previous runs. Only links are removed, never real folders, and deleting a link does not touch its target.
Get-ChildItem -LiteralPath $failedDir -Force | Where-Object { $_.LinkType } | ForEach-Object { $_.Delete() }

# Link every direct child of tmp-run that has no ok.txt (the test didn't finish successfully).
if (Test-Path -LiteralPath $runDir -PathType Container) {
    Get-ChildItem -LiteralPath $runDir -Directory -Force |
        Where-Object { -not (Test-Path -LiteralPath (Join-Path $_.FullName "ok.txt") -PathType Leaf) } |
        ForEach-Object {
            $link = Join-Path $failedDir $_.Name
            if (Test-Path -LiteralPath $link) {
                Write-Warning "Skipping '$($_.Name)': '$link' already exists and is not a link."
                return
            }
            New-Item -ItemType SymbolicLink -Path $link -Target $_.FullName | Out-Null
        }
}

code $failedDir
