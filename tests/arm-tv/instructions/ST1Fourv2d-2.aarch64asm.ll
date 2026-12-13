; st1 with 4 registers stores them one after another, without the
; interleaving of st4: bytes 8..15 hold v0[1], which is 0 (st4 would
; put v1[0], all ones, there)
define i64 @f() {
  ret i64 0
}
