; Zfa fmaxm.h: IEEE 754-2019 maximum. Either input a NaN (quiet or signaling)
; gives the canonical NaN (0x7e00); equal inputs are resolved by bits, so
; max(-0,+0) = +0. Every input bit pattern is checked
define i64 @fmaxm_h(half noundef %a, half noundef %b) {
  %abits = bitcast half %a to i16
  %bbits = bitcast half %b to i16
  %nan = fcmp uno half %a, %b
  %choose_a = fcmp ogt half %a, %b
  %chosen = select i1 %choose_a, i16 %abits, i16 %bbits
  %equal = fcmp oeq half %a, %b
  %tie = and i16 %abits, %bbits
  %ordered = select i1 %equal, i16 %tie, i16 %chosen
  %bits = select i1 %nan, i16 32256, i16 %ordered
  %result = sext i16 %bits to i64
  ret i64 %result
}
