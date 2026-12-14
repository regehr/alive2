; ERROR: inline asm: unsupported operand modifier 'x'
; with -asm-input, llc never sees the source's inline asm, which it would reject
@g = global i64 0
define <4 x i32> @f(ptr %p) {
  %r = call <4 x i32> asm sideeffect "mov ${0:x}.16b, ${0:x}.16b", "=w"()
  ret <4 x i32> %r
}
