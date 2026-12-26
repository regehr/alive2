; the lifted code must not be taken for the body of the function it calls:
; LLVM would conclude that the call never returns

define i32 @f(i32 %x) {
  %r = call i32 @f(i32 %x)
  ret i32 %r
}
