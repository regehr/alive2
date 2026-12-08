; The value of a volatile store is observable, even if it's the address of a
; local, so the local can't be shrunk.
define void @src() {
  %buf = alloca [8 x i8]
  store volatile ptr %buf, ptr null
  ret void
}

define void @tgt() {
  %buf = alloca [4 x i8]
  store volatile ptr %buf, ptr null
  ret void
}

; ERROR: Source is more defined than target
