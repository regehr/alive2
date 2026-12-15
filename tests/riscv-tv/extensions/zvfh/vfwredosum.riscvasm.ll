; vfwredosum.vs at SEW = 16 widens the f16 elements to the f32 vs1[0] and
; adds there: 2048 + 1 + 1 = 2050 exactly (0x45002000), where an f16 sum
; would give 2048
define i32 @f() "target-features"="+zvfh" {
  ret i32 1157636096
}
