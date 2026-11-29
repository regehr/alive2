; ERROR: inline asm refers to symbol 'nosuch', which is not a function or global variable of the source module
;
; the asm names a symbol that the module doesn't declare
define i64 @f() {
  %r = call i64 asm "adrp $0, nosuch\0Aldr $0, [$0, :lo12:nosuch]", "=r"()
  ret i64 %r
}
