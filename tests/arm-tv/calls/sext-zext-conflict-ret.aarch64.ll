; the call site says signext but the callee's declaration says zeroext;
; like SelectionDAG, the lifter gives signext precedence
declare zeroext i8 @g()

define i32 @caller() {
  %r = call signext i8 @g()
  %e = sext i8 %r to i32
  ret i32 %e
}
