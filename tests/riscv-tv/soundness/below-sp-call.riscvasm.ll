; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; The saved ra and x are below sp during the call, so a callee with a frame
; overwrites them. psABI: "Procedures must not rely upon the persistence of
; stack-allocated data whose addresses lie below the stack pointer."
; The lifter doesn't clobber that memory at a call.
declare void @g()
define i64 @test(i64 %x) {
  call void @g()
  ret i64 %x
}
