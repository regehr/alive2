; CHECK: 1 incorrect transformations

; A single-precision box is insufficient for a bfloat return.
; Reject even when the low bits happen to encode a canonical NaN.
define bfloat @nanbox_return_bfloat_wrong() {
  ret bfloat 0xR7FC0
}
