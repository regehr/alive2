; GlobalISel returns a bfloat with "fmv.w.x fa0, a0", which NaN-boxes a 32-bit
; value, so bits 16-31 of fa0 aren't all ones as they should be for a 16-bit
; value. The psABI (riscv-cc.adoc) says that an argument narrower than FLEN is
; "1-extended (NaN-boxed) to FLEN bits", and that __bf16 has the same passing
; and return rules as _Float16.
;
; reproduce with
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
;     --global-isel <this file>
; which reports "Source is more defined than target". Without --global-isel, it
; verifies.
;
; found in CodeGen/RISCV/bfloat.ll, i16_to_bfloat

define bfloat @f(i16 %x) {
  %r = bitcast i16 %x to bfloat
  ret bfloat %r
}
