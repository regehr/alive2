; clobbering callee-saved FP registers around a call
define void @f() {
  call void asm sideeffect "", "~{d8},~{d9}"()
  call void @bar()
  ret void
}

declare void @bar()
