; CHECK: 1 incorrect transformations

; an LLVM bug: AArch64InstrInfo.td turns this f16 -> i32 -> f16 round trip
; into fcvtzs h0, h0 / scvtf h0, h0, which go through a 16-bit integer.
; FCVTZS (scalar, SIMD&FP) at half precision saturates to 16 bits, so a
; value such as -33440.0, which fits an i32, comes back as -32768.0

define half @f(half %x) "target-features"="+fullfp16" {
  %i = fptosi half %x to i32
  %r = sitofp i32 %i to half
  ret half %r
}
