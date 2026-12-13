; TEST-ARGS: -terse -test-replace-ptrtoint
; a ptrtoint narrower than a pointer truncates it, so the round trip must not
; collapse into a gep, which would not
; CHECK: inttoptr i32 %i2 to ptr
; CHECK-NOT: getelementptr
define ptr @f(ptr %p, i32 %idx) {
  %i1 = ptrtoint ptr %p to i32
  %i2 = add i32 %i1, %idx
  %i3 = inttoptr i32 %i2 to ptr
  ret ptr %i3
}
