; an S operand: the asm loads from a global whose name llc fills in
@g = global i64 0

define i64 @f(i64 %a) {
  store i64 %a, ptr @g
  %r = call i64 asm "lui $0, %hi($1)\0Ald $0, %lo($1)($0)", "=r,S,~{memory}"(ptr @g)
  ret i64 %r
}
