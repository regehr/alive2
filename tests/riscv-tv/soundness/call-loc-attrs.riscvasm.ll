; CHECK-NOT: Transformation seems to be correct!
;
; One tail call stands for both source calls, but doesn't sign-extend x as the
; second one requires. Its .loc names only the first call, so the
; lifter can't take the ABI attributes from there. It rejects this as
; ambiguous, as happens without the .loc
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
