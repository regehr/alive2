; CHECK: 1 incorrect transformations
;
; pack puts rs1 in the low half, so swapping the operands is wrong
define i64 @f(i64 %a, i64 %b) {
  %lo = and i64 %a, 4294967295
  %hi = shl i64 %b, 32
  %r = or i64 %lo, %hi
  ret i64 %r
}
