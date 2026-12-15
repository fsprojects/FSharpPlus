// Tests: plain console runner. Compiler flags come from Directory.Build.props
// (LangVersion=preview, --warnon:3559 as error, nowarn 42).
module Check

let mutable failures = 0

let check name (expected: 'a) (actual: 'a) =
    if expected = actual then printfn $"  PASS: {name}"
    else
        failures <- failures + 1
        printfn $"  FAIL: {name} -- expected %A{expected}, got %A{actual}"

let section (name: string) = printfn $"\n== {name} =="
