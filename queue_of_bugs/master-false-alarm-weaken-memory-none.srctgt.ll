; FALSE ALARM on master: tgt only drops a call-site attribute.
; Alive2 says "Source is more defined than target".

declare void @any()
declare void @f()

define void @src() {
  call void @any()
  call void @f() memory(none)
  ret void
}

define void @tgt() {
  call void @any()
  call void @f() memory(read)
  ret void
}
