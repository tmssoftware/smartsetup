# Check we get a correct error message.

. test.setup

tms config-write -p:"tms smart setup options:excluded products=[tms.biz.aurelius]" 

$result = Invoke-WithExitCodeIgnored{tms fetch tms.bis.aurelius}
CheckTextHasString -Text "$result" -Message '*Could not find any products matching tms.bis.aurelius*'