; scvtf h0, w0, #2 where the integer is small enough that the IR's
; conversion is exact
define half @f(i32 %x0) "target-features"="+fullfp16" {
  %x = and i32 %x0, 1023
  %a = sitofp i32 %x to half
  %r = fmul half %a, 0xH3400
  ret half %r
}
