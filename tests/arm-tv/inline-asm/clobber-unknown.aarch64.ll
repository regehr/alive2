; ERROR: inline asm: unsupported clobber 'foo'
define void @f() {
  call void asm sideeffect "nop", "~{foo}"()
  ret void
}
