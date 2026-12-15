; CHECK: 1 incorrect transformations
; claims that facgt is true for a NaN, in fac-fcm-scalar
define i32 @f() "target-features"="+fullfp16" {
  ret i32 15
}
