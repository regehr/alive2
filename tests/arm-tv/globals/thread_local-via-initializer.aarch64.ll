; a thread-local variable that the function reaches only through another
; global's initializer is still rejected
; ERROR: thread_local not supported

@t = thread_local global i32 0
@g = global ptr @t

define ptr @f() {
  %v = load ptr, ptr @g
  ret ptr %v
}
