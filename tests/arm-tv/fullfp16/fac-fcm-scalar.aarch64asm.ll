; scalar compares, each giving all ones or zero: facge h (|-2.0| >= 1.0,
; true), facgt s (a NaN, false), fcmeq h (+0.0 == -0.0, true), fcmle d
; against zero (-0.0, true), fcmlt h against zero (-0.0, false). bits 0-4
; of the result are those five
define i32 @f() "target-features"="+fullfp16" {
  ret i32 13
}
