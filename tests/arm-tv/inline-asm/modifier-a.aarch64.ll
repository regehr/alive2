; the a modifier prints a register as an address
define void @f(ptr %p) {
  call void asm sideeffect "prfm pldl1keep, ${0:a}", "r"(ptr %p)
  ret void
}
