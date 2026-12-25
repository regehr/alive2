; TEST-ARGS: -terse -test-replace-ptrtoint
define ptr @f(i1 %c, ptr %p, ptr %p2) {
  %i = ptrtoint ptr %p to i64
  %j = ptrtoint ptr %p2 to i64
  %a = add i64 %j, 4
  %s = select i1 %c, i64 %i, i64 %a
  %q = inttoptr i64 %s to ptr
  ret ptr %q
}

; CHECK: getelementptr i8, ptr %p2, i64 4
; CHECK: select i1 %c, ptr %p, ptr
; CHECK-NOT: inttoptr
; CHECK-NOT: ptrtoint
