; TEST-ARGS: -terse -test-replace-ptrtoint
; InstCombine turns an add to an aligned address into an or disjoint
define ptr @f(ptr align 16 %p) {
  %i = ptrtoint ptr %p to i64
  %a = or disjoint i64 %i, 8
  %q = inttoptr i64 %a to ptr
  ret ptr %q
}

; CHECK: getelementptr i8, ptr %p, i64 8
; CHECK-NOT: inttoptr
; CHECK-NOT: ptrtoint
