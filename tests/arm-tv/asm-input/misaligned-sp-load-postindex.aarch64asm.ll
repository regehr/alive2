; CHECK: 1 incorrect
; the pre-indexed store checks SP before writeback, so it is fine, but
; the post-indexed load then uses the misaligned SP as its base

define i64 @f(i64 %x) {
  ret i64 %x
}
