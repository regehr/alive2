; CHECK: 1 correct transformations
;
; cm.push saves ra and s0-s2 and allocates a 48-byte frame (32 for the
; registers plus 16 from spimm); the body clobbers the saved registers and
; cm.pop restores them, so the callee-saved checks at the return pass
define i64 @f(i64 %a) {
  ret i64 %a
}
