; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; The saved x30 and x are below sp during the call, so a callee with a frame
; overwrites them. AAPCS64 only protects stack memory at or above sp. The
; lifter doesn't clobber the rest at a call.
declare void @g()
define i64 @test(i64 %x) {
  call void @g()
  ret i64 %x
}
