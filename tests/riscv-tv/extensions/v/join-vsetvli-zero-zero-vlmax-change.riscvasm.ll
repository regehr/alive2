; CHECK: ERROR: vsetvli zero, zero, ... changes VLMAX, which is reserved
;
; VLMAX changes on only one of the paths
define i64 @f(i64 %d, i64 %c) {
  ret i64 4
}
