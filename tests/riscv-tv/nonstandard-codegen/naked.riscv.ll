; ERROR: naked functions are not supported

define void @f() naked {
  call void asm sideeffect "ret", ""()
  unreachable
}
