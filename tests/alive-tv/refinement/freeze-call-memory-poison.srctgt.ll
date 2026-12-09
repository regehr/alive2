; Matching the call needs %x == 1, and then the target's poison store is a
; memory mismatch. Checking UB and memory separately misses this.
; ERROR: Mismatch in memory

declare void @g(i8) willreturn nounwind nofree memory(inaccessiblemem: readwrite)

define void @src(ptr dereferenceable(1) %p) {
  store i8 0, ptr %p
  %x = freeze i8 undef
  call void @g(i8 %x)
  ret void
}

define void @tgt(ptr dereferenceable(1) %p) {
  store i8 0, ptr %p
  call void @g(i8 1)
  store i8 poison, ptr %p
  ret void
}
