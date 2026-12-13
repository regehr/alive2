; a thread-local variable that the function never uses doesn't stop it from
; being verified

@t = thread_local global i32 0

define i32 @f(i32 %x) {
  ret i32 %x
}
