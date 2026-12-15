; vfnmsub.vv vd, vs1, vs2: vd = -(vs1 * vd) + vs2: -(2 * 3) + 1 = -5
; (0xc500)
define i64 @f() "target-features"="+zvfh" {
  ret i64 14195562632567637248
}
