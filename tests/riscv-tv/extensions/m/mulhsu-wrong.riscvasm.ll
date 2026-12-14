; CHECK: 1 incorrect transformations
; mulhsu treats rs1 as signed and rs2 as unsigned, not the other way around
define i64 @test(i64 %a, i64 %b) {
  %as = sext i64 %a to i128
  %bs = sext i64 %b to i128
  %au = zext i64 %a to i128
  %bu = zext i64 %b to i128
  %pss = mul i128 %as, %bs
  %psu = mul i128 %au, %bs
  %puu = mul i128 %au, %bu
  %hss = lshr i128 %pss, 64
  %hsu = lshr i128 %psu, 64
  %huu = lshr i128 %puu, 64
  %tss = trunc i128 %hss to i64
  %tsu = trunc i128 %hsu to i64
  %tuu = trunc i128 %huu to i64
  %x = add i64 %tss, %tsu
  %r = add i64 %x, %tuu
  ret i64 %r
}
