define <vscale x 2 x half> @f(<vscale x 2 x i1> %m, <vscale x 2 x half> %a, half %s) "target-features"="+zvfh" {
  %i = insertelement <vscale x 2 x half> poison, half %s, i64 0
  %b = shufflevector <vscale x 2 x half> %i, <vscale x 2 x half> poison, <vscale x 2 x i32> zeroinitializer
  %r = select <vscale x 2 x i1> %m, <vscale x 2 x half> %b, <vscale x 2 x half> %a
  ret <vscale x 2 x half> %r
}
