; TEST-ARGS: -terse -test-replace-ptrtoint
; one of the addresses doesn't come from a pointer, so this has to stay
define ptr @f(i1 %c, ptr %p, i64 %x) {
entry:
  %i = ptrtoint ptr %p to i64
  br i1 %c, label %t, label %m
t:
  br label %m
m:
  %a = phi i64 [ %i, %entry ], [ %x, %t ]
  %q = inttoptr i64 %a to ptr
  ret ptr %q
}

; CHECK: inttoptr i64 %a to ptr
; CHECK-NOT: phi ptr
