; ERROR: inline asm: operand 0 is pinned to a misaligned register group
; llc would reject this too, but with -asm-input it never sees it
define <vscale x 4 x i32> @f() {
  %r = call <vscale x 4 x i32> asm "vmv.v.i v9, 0", "={v9}"()
  ret <vscale x 4 x i32> %r
}
