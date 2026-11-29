; ERROR: inline asm refers to symbol 'nosuch', which is not a function or global variable of the source module
;
; the asm names a symbol that the module doesn't declare
define i64 @f() {
  %r = call i64 asm "lui $0, %hi(nosuch)\0Ald $0, %lo(nosuch)($0)", "=r"()
  ret i64 %r
}
