; TEST-ARGS: -terse -test-replace-ptrtoint
; [base, index] plus an offset: every add in the chain becomes a gep
define ptr @f(ptr %p, i64 %x, i64 %y) {
  %i = ptrtoint ptr %p to i64
  %a = add i64 %x, %i
  %b = sub i64 %a, %y
  %q = inttoptr i64 %b to ptr
  ret ptr %q
}

; CHECK: getelementptr i8, ptr %p, i64 %x
; CHECK: sub i64 0, %y
; CHECK: getelementptr i8
; CHECK-NOT: inttoptr
; CHECK-NOT: ptrtoint
