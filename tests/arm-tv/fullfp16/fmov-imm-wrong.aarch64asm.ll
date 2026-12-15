; CHECK: 1 incorrect transformations
; fmov #1.5 instead of 1.0
define half @f() "target-features"="+fullfp16" {
  ret half 0xH3C00
}
