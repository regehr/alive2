; ERROR: code generation failed: could not allocate input reg for constraint '{ip0}'
; llc reports this as an error and carries on, emitting assembly that
; doesn't implement the inline asm; that used to give a bogus mismatch
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $1, #1", "=r,{ip0}"(i64 %a)
  ret i64 %r
}
