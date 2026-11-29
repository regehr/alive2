; the asm increments a global it names itself, which the source then reads
@g = global i64 0

define i64 @f(i64 %a) {
  store i64 %a, ptr @g
  call void asm sideeffect "lui t0, %hi(g)\0Ald t1, %lo(g)(t0)\0Aaddi t1, t1, 1\0Asd t1, %lo(g)(t0)", "~{x5},~{x6},~{memory}"()
  %r = load i64, ptr @g
  ret i64 %r
}
