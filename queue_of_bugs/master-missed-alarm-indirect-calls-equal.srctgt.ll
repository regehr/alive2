; MISSED ALARM on master: the store may change what the 2nd call returns, so
; %a can't replace %b. Alive2 says this is correct.
; FnCallInput::refines only compares memory if canReadSomething().isTrue(),
; which is never the case for calls to unknown functions.

define i8 @src(ptr %p, ptr %q) {
  %a = call i8 %p()
  store i8 0, ptr %q
  %b = call i8 %p()
  ret i8 %b
}

define i8 @tgt(ptr %p, ptr %q) {
  %a = call i8 %p()
  store i8 0, ptr %q
  %b = call i8 %p()
  ret i8 %a
}
