; ERROR: inline asm: unsupported operand modifier 'z'
; with -asm-input, llc never sees the source's inline asm, which it would reject
@g = global i64 0
define <vscale x 2 x i32> @f(ptr %p) {
  %r = call <vscale x 2 x i32> asm sideeffect "vmv.v.i ${0:z}, 0", "=^vr"()
  ret <vscale x 2 x i32> %r
}
