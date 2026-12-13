; st1 with 3 registers stores them one after another, without the
; interleaving of st3: bytes 8..15 hold v0[1], which is 0 (st3 would
; put v1[0], all ones, there)
define i64 @f() {
  ret i64 0
}
