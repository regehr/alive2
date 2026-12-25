; TEST-ARGS: -terse -test-replace-ptrtoint
; realigning a stack pointer
define ptr @f(ptr %p) {
  %i = ptrtoint ptr %p to i64
  %a = add i64 %i, -128
  %m = and i64 %a, -64
  %b = add i64 %m, 16
  %q = inttoptr i64 %b to ptr
  ret ptr %q
}

; CHECK: getelementptr i8, ptr %p, i64 -128
; CHECK: llvm.ptrmask.p0.i64
; CHECK: getelementptr i8
; CHECK-NOT: inttoptr
; CHECK-NOT: ptrtoint
