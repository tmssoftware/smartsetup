#check webcore. we will use a fixed version, because newer ones seem to be moved to zip by mistake

. test.setup

tms fetch tms.webcore:2.7.2.1

if (-not (Test-Path "Downloads\CurrentVersions\tms.webcore_production_2.7.2.1.tar.zst")) {
    throw "tar.zst file not found. Please check if the version is correct and available."
}

