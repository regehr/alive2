; CHECK: ERROR: we don't support a call argument passed at UNSUPPORTED yet

; v8-v23 hold only two LMUL = 8 groups, so the third argument is passed
; by reference, which is not modeled
declare void @g(<vscale x 8 x i64>, <vscale x 8 x i64>, <vscale x 8 x i64>)
define void @f(<vscale x 8 x i64> %a, <vscale x 8 x i64> %b) {
  call void @g(<vscale x 8 x i64> %a, <vscale x 8 x i64> %b, <vscale x 8 x i64> %a)
  ret void
}
