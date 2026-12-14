; XFAIL: global symbol '__unnamed_1' not found
; nameGlobals() names @0 only after llc has called it __unnamed_1
declare i32 @0()
define i32 @f() {
  %v = call i32 @0()
  ret i32 %v
}
