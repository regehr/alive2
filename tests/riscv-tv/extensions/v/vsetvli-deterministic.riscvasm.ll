; XFAIL: 1 incorrect transformations
;
; vset{i}vli picks the same vl for the same AVL and VLMAX, so the two
; vsetivlis agree and this returns 0 on real hardware. With VLMAX = 4 and
; AVL = 5, the lifter lets each pick 3 or 4 independently, which gives a
; false alarm
define i64 @f() {
  ret i64 0
}
