; FALSE ALARM on master: %p can't read anything that @w writes, so the calls can
; be swapped. Alive2 says "Source is more defined than target".
; Fn call ranges are recorded, as canOnlyRead(Inaccessible).isTrue() never holds
; for calls to unknown functions.

declare void @w() memory(write, inaccessiblemem: none) nounwind willreturn

define void @src(ptr %p) {
  call void @w()
  call void %p() memory(inaccessiblemem: read) nounwind willreturn
  ret void
}

define void @tgt(ptr %p) {
  call void %p() memory(inaccessiblemem: read) nounwind willreturn
  call void @w()
  ret void
}
