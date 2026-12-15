; the tiny code model makes llc take a dso_local function's address with
; "adr x0, g"

declare dso_local void @g()

define ptr @f() {
  ret ptr @g
}

!llvm.module.flags = !{!0}
!0 = !{i32 1, !"Code Model", i32 0}
