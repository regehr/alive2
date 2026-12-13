; ERROR: inline asm: two outputs share a register
define i64 @f() {
  %r = call {i64, i64} asm "mov x0, #1", "={x0},={x0}"()
  %a = extractvalue {i64, i64} %r, 0
  ret i64 %a
}
