; TEST-ARGS: --disable-undef-input

define <vscale x 2 x i8> @src(<vscale x 2 x i8> %a, <vscale x 2 x i8> %b) {
  %vs = call i32 @llvm.vscale.i32()
  %evl = mul i32 %vs, 2
  %r = call <vscale x 2 x i8> @llvm.vp.udiv.nxv2i8(<vscale x 2 x i8> %a, <vscale x 2 x i8> %b, <vscale x 2 x i1> splat (i1 true), i32 %evl)
  ret <vscale x 2 x i8> %r
}

define <vscale x 2 x i8> @tgt(<vscale x 2 x i8> %a, <vscale x 2 x i8> %b) {
  %r = udiv <vscale x 2 x i8> %a, %b
  ret <vscale x 2 x i8> %r
}
