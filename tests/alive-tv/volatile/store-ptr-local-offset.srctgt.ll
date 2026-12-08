; The value of a volatile store is observable, even if it's the address of a
; local (e.g., a DMA buffer address written to an MMIO register).
define void @src() {
  %buf = alloca [8 x i8]
  store volatile ptr %buf, ptr null
  ret void
}

define void @tgt() {
  %buf = alloca [8 x i8]
  %g = getelementptr i8, ptr %buf, i64 4
  store volatile ptr %g, ptr null
  ret void
}

; ERROR: Source is more defined than target
