; the asm increments a global it names itself, which the source then reads
@g = global i64 0

define i64 @f(i64 %a) {
  store i64 %a, ptr @g
  call void asm sideeffect "adrp x9, g\0Aldr x10, [x9, :lo12:g]\0Aadd x10, x10, #1\0Astr x10, [x9, :lo12:g]", "~{x9},~{x10},~{memory}"()
  %r = load i64, ptr @g
  ret i64 %r
}
