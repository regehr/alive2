; ERROR: expected BR/BLR to map to an indirect call
; a call to a global variable is a call through a constant, which LLVM
; doesn't count as indirect, so it can't be matched with the BLR
@gv = external global i8
define void @f() {
  call void @gv()
  ret void
}
