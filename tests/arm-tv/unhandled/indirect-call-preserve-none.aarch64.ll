; CHECK: ERROR: Only the C and fast calling conventions are supported
;
; An indirect call's convention comes from its call site alone. This one
; used to be lifted as a C call, so assembly that kept %x in x19 across
; it, which a preserve_none callee may clobber, was accepted.
define i64 @f(ptr %p, i64 %x) {
  call preserve_nonecc void %p()
  ret i64 %x
}
