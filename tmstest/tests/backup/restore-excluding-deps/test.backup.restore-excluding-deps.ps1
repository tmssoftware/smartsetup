#Check that a excluded dep is not restored

. test.setup

tms backup tms.snapshot.zip -include:tms.biz.aurelius
$result =Invoke-WithExitCodeIgnored{tms restore tms.snapshot.zip -exclude:tms.biz.bcl -test-offline -skip-register}

CheckLogHasString 'Skipped restoring dependency "tms.biz.bcl" because it was excluded in the command line'
CheckTextHasString -Text "$result" -Message '*The product "TMS Aurelius" requires the product "TMS BIZ Core Library" to build*'

tms uninstall *
tms config-write -p:"tms smart setup options:excluded products=[tms.biz.bcl]" 
$result =Invoke-WithExitCodeIgnored{tms restore tms.snapshot.zip -test-offline -skip-register}
CheckLogHasString 'from "tms.snapshot.zip" because it is in the "excluded products" section of tms.config.yaml'
CheckTextHasString -Text "$result" -Message '*The product "TMS Aurelius" requires the product "TMS BIZ Core Library" to build*'
