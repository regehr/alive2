; src has an extra local block, so local block ids differ between src and tgt.
; The pointer returned by @f must refer to the same argument block in both.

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
  ret ptr %r
}

declare ptr @f(ptr, ptr)
