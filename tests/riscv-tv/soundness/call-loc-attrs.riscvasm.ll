; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; One tail call stands for both source calls, but doesn't sign-extend x as the
; second one requires. Its .loc names the first call, and the lifter takes the
; ABI attributes from there without considering the other call. Rejecting this
; as ambiguous, as happens without the .loc, would be fine too.
declare void @g(i8)
define void @test(i1 %c, i8 %x) {
  br i1 %c, label %a, label %b
a:
  call void @g(i8 %x)
  ret void
b:
  call void @g(i8 signext %x)
  ret void
}
