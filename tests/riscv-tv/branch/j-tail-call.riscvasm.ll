; XFAIL: op0.isExpr()
; a jump to a symbol outside the function is a tail call; liftJump() finds
; the target in operand 1, but doDirectCall() reads operand 0, which is x0
declare i64 @g(i64)
define i64 @test(i64 %a) {
  %r = tail call i64 @g(i64 %a)
  ret i64 %r
}
