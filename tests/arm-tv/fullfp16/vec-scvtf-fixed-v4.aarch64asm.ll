; scvtf v0.4h, v0.4h, #2 on -4, 32767, 1 and 3: -1.0, 8191.75 rounded to
; 8192.0, 0.25 and 0.75
define i64 @f() "target-features"="+fullfp16" {
  ret i64 4179397630683560960
}
