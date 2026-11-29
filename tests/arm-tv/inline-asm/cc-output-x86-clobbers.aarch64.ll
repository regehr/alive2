; front ends add the x86 clobbers dirflag, fpsr, and flags to every asm;
; this is test_cccc from LLVM's inline-asm-flag-output.ll
define i32 @f(i32 %a) {
  %r = call { i32, i32 } asm "subs $0, $0, #3", "=r,={@cccc},0,~{dirflag},~{fpsr},~{flags}"(i32 %a)
  %v = extractvalue { i32, i32 } %r, 0
  %c = extractvalue { i32, i32 } %r, 1
  %s = add i32 %v, %c
  ret i32 %s
}
