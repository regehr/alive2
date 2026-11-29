; an S operand: the asm loads from a global whose name llc fills in
@var = global i64 0

define i64 @f(i64 %a) {
  store i64 %a, ptr @var
  %r = call i64 asm "adrp $0, $1\0Aldr $0, [$0, :lo12:$1]", "=r,S,~{memory}"(ptr @var)
  ret i64 %r
}
