; "Sign dance": r[i] = |a[i]| pointing away from b[i], unless a[i] is
; unordered with b[i], in which case -b[i].
; llc folds the fneg/fabs/copysign chain into one vfsgnjn.vv, builds the
; uno mask from two vmfne self-compares, and lowers the select to a masked
; vfneg.v under the mask-undisturbed (mu) policy.
define <vscale x 4 x half> @signdance(<vscale x 4 x half> %a, <vscale x 4 x half> %b) "target-features"="+zvfh" {
  %na  = fneg <vscale x 4 x half> %a
  %abs = call <vscale x 4 x half> @llvm.fabs.nxv4f16(<vscale x 4 x half> %na)
  %nb  = fneg <vscale x 4 x half> %b
  %cs  = call <vscale x 4 x half> @llvm.copysign.nxv4f16(<vscale x 4 x half> %abs, <vscale x 4 x half> %nb)
  %uno = fcmp uno <vscale x 4 x half> %a, %b
  %r   = select <vscale x 4 x i1> %uno, <vscale x 4 x half> %nb, <vscale x 4 x half> %cs
  ret <vscale x 4 x half> %r
}
