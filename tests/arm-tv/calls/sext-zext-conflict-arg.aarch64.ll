; the call site says signext but the callee's definition says zeroext;
; like SelectionDAG, the lifter gives signext precedence
define void @callee(i8 zeroext %x) {
  ret void
}

define void @caller(i8 %x) {
  call void @callee(i8 signext %x)
  ret void
}
