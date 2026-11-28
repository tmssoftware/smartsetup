# Delphi CE by default opens adb.exe, which keeps running, and leaves the pipes open.
# this can cause a deadlock where powershell never returns, because it is waiting
# for adb to finish, even when tms already did. We now try not to load adb, and also
# do not inherit the handles so this doesn't happen. In this test we will check we can still
# compile in android. 

. test.setup
tms server-enable community

tms config-write -p:configuration-for-all-products:replace-platforms=[android64]  -p:configuration-for-all-products:replace-delphi-versions=[$Global:CurrentDelphiCEVersionId]

# pipe the result to a variable so we can check pipe deadlocks.
$result = tms install turbopack.abbrevia -test-delphi-ce
$result
tms uninstall *


