; TEST-ARGS: --single-vscale=2

define i32 @src(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call <vscale x 2 x i32> @llvm.vp.udiv.nxv2i32(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b, <vscale x 2 x i1> splat (i1 true), i32 2)
  %e = extractelement <vscale x 2 x i32> %r, i64 3
  ret i32 %e
}

define i32 @tgt(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  ret i32 poison
}
