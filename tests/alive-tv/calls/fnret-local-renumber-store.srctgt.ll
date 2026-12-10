; Like fnret-local-renumber, but the locals escape through stores rather than
; as call arguments, and are allocated in a different order in src and tgt.
; Returned local pointers are only mapped from src to tgt through the call's
; pointer arguments, so this is a false alarm for now.

; XFAIL: Value mismatch

@g = global ptr null
@h = global ptr null

define ptr @src() {
  %a = alloca i8
  %b = alloca i64
  store ptr %a, ptr @g
  store ptr %b, ptr @h
  %r = call ptr @f()
  ret ptr %r
}

define ptr @tgt() {
  %b = alloca i64
  %a = alloca i8
  store ptr %a, ptr @g
  store ptr %b, ptr @h
  %r = call ptr @f()
  ret ptr %r
}

declare ptr @f()
