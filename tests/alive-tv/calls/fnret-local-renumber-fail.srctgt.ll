; @f may return %b, so tgt can't assume it returns %a.
; Local block ids differ between src and tgt.

; ERROR: Value mismatch

define ptr @src() {
  %d = alloca i8
  %a = alloca i8
  %b = alloca i64
  %r = call ptr @f(ptr %a, ptr %b)
  ret ptr %r
}

define ptr @tgt() {
  %a = alloca i8
  %b = alloca i64
  %r = call ptr @f(ptr %a, ptr %b)
  ret ptr %a
}

declare ptr @f(ptr, ptr)
