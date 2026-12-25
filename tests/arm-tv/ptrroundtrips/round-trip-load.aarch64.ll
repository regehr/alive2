; TEST-ARGS: -terse -test-replace-ptrtoint
; a loaded address must stay an integer: the bytes may come from more than one
; pointer, and Alive2's pointer load would then return the wrong address
define ptr @f(ptr %m) {
  %a = load i64, ptr %m, align 1
  %q = inttoptr i64 %a to ptr
  ret ptr %q
}

; CHECK: load i64
; CHECK: inttoptr i64 %a to ptr
