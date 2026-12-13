; ERROR: data (.byte, .inst, .ascii, or similar) in a code section is not supported
; .inst emits an instruction as raw bytes, which the lifter can't see; it
; used to be dropped, so this validated as the identity
define i64 @f(i64 %a) {
  %r = add i64 %a, 1
  ret i64 %r
}
