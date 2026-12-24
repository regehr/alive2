; select (fcmp nsz oeq %a, 0.0), 0.0, %b is lowered to "fcsel s0, s0, s1, eq"
; on AArch64, which returns %a (possibly -0.0) where the source returns +0.0
;
; llc -mtriple=aarch64 emits
;
;   fcmp    s0, #0.0
;   fcsel   s0, s0, s1, eq
;   ret
;
; For %a = -0.0 the compare is true, so the source returns the constant +0.0
; but the target returns %a = -0.0.
;
; The only nsz flag is on the fcmp. LangRef: "nsz: No Signed Zeros - Unless
; otherwise mentioned, the sign bit of 0.0 or -0.0 input operands can be
; non-deterministically flipped." On an fcmp that only covers the compare's
; inputs, and flipping %a's sign doesn't change "oeq 0.0". The select has no
; nsz, so its result has to be exactly +0.0. Replacing the constant with %a
; would need nsz on the select.
;
; LLVM's own test (CodeGen/AArch64/fcsel-zero.ll) checks for this output, so
; LLVM seems to read nsz on an fcmp more broadly than LangRef does. Either
; the lowering or LangRef needs to change. The same pattern shows up with
; une/ueq/one and with double, and in
; CodeGen/AArch64/fmaximumnum-fminimumnum-select.ll max_oge
; (fcmp nsz oge %mul, 0.0; select ..., %mul, 0.0 becomes fmaxnm %mul, +0.0,
; which picks +0.0 over -0.0 where the select must return %mul = -0.0).
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu \
;     aarch64-fcmp-nsz-select-zero.ll
; which reports "Value mismatch" with %a = -0.0, %b = +0.0,
; source value +0.0, target value -0.0
;
; found by the logs-aarch64 run: CodeGen/AArch64/fcsel-zero.ll (all 8
; functions) and CodeGen/AArch64/fmaximumnum-fminimumnum-select.ll max_oge

define float @f(float %a, float %b) {
  %t = fcmp nsz oeq float %a, 0.0
  %v = select i1 %t, float 0.0, float %b
  ret float %v
}
