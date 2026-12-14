; XFAIL: global symbol '__unnamed_1' not found
; nameGlobals() names @0 only after llc has called it __unnamed_1
@0 = external global i32
define i32 @f() {
  %v = load i32, ptr @0
  ret i32 %v
}
