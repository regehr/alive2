; the unsigned twin of fptosi-sitofp-i16-saturates is correct, since no
; half is 65536 or larger
define half @f(half %x) "target-features"="+fullfp16" {
  %i = fptoui half %x to i32
  %r = uitofp i32 %i to half
  ret half %r
}
