; the vector overflow intrinsic returns a struct of scalable vectors, and
; RVV computes it with vsadd.vv
define <vscale x 2 x i64> @test(<vscale x 2 x i64> %a, <vscale x 2 x i64> %b) {
  %s = call {<vscale x 2 x i64>, <vscale x 2 x i1>} @llvm.sadd.with.overflow.nxv2i64(<vscale x 2 x i64> %a, <vscale x 2 x i64> %b)
  %v = extractvalue {<vscale x 2 x i64>, <vscale x 2 x i1>} %s, 0
  %o = extractvalue {<vscale x 2 x i64>, <vscale x 2 x i1>} %s, 1
  %r = select <vscale x 2 x i1> %o, <vscale x 2 x i64> zeroinitializer, <vscale x 2 x i64> %v
  ret <vscale x 2 x i64> %r
}
