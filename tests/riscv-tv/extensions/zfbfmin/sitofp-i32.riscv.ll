; without Zfbfmin this rounds twice (see bfloat/sitofp-i32-double-rounding);
; with it, llc rounds to odd first
define bfloat @f(i32 %x) "target-features"="+zfbfmin" {
  %r = sitofp i32 %x to bfloat
  ret bfloat %r
}
