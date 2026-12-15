; FADDP: lane 0 is Vn[0] + Vn[1] and lane 1 is Vm[0] + Vm[1]; with only a
; qNaN (0x7fc00005) in Vm, lane 0 is 2.0 (0x40000000)
define i64 @f() {
  ret i64 9205357660893872128
}
