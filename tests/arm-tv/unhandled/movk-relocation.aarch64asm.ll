; CHECK: ERROR: MOVKXi with a relocation operand is not supported
; reduced from CodeGen/AArch64/tagged-globals-static.ll

@global = external global i32

define ptr @f() {
  ret ptr @global
}
