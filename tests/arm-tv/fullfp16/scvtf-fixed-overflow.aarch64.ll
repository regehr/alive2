; CHECK: 1 incorrect transformations

; an LLVM bug: AArch64 folds an int-to-half conversion followed by a
; multiply by 2^-fbits into scvtf h0, w0, #fbits. FixedToFP rounds
; x / 2^fbits once, but in the IR the conversion rounds first, and it can
; overflow: 65520 becomes +inf, and +inf * 0.25 is +inf, where
; scvtf h0, w0, #2 gives 16384.0

; the input is limited to 65520..65535 only to keep the solver quick
define half @f(i32 %x0) "target-features"="+fullfp16" {
  %x1 = and i32 %x0, 15
  %x = add i32 %x1, 65520
  %a = sitofp i32 %x to half
  %r = fmul half %a, 0xH3400
  ret half %r
}
