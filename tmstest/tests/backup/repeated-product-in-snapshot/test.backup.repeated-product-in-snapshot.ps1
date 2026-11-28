# test that repeated products in snapshot report a readable error message

. test.setup

$result = Invoke-WithExitCodeIgnored {
    tms restore ./tms.snapshot1.yaml -skip-register
}

CheckTextHasString -Text "$result" -Message '*Repeated product in snapshot: "tms.biz.aurelius". In line 12 of file*'