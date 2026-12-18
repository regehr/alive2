; a jump table dispatch in dead code: llc drops the branch to it, but not
; the code itself. it must not be taken for an indirect tail call
define i64 @f(i64 %x, i64 %y) {
  ret i64 %x
}
