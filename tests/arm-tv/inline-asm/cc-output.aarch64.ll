; a condition code output: whether the compare found a < b, signed
define i32 @f(i64 %a, i64 %b) {
  %r = call i32 asm "cmp $1, $2", "={@cclt},r,r"(i64 %a, i64 %b)
  %c = icmp slt i64 %a, %b
  %z = zext i1 %c to i32
  %s = add i32 %r, %z
  ret i32 %s
}
