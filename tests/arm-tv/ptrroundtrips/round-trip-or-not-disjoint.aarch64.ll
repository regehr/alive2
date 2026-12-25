; TEST-ARGS: -terse -test-replace-ptrtoint
; an or that isn't disjoint isn't an add
define ptr @f(ptr %p) {
  %i = ptrtoint ptr %p to i64
  %a = or i64 %i, 8
  %q = inttoptr i64 %a to ptr
  ret ptr %q
}

; CHECK: inttoptr i64 %a to ptr
; CHECK-NOT: getelementptr
