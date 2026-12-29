; GlobalISel stores through x0 after a call, without having saved it:
;
;   bl    g
;   str   s0, [x0]
;
; g's first argument is marked "returned", so AArch64's getMaskForArgs
; (AArch64CallLowering.cpp) assumes that g returns it in x0, and so preserves
; x0. But the argument is a float, which is passed and returned in s0.
; SelectionDAG makes this assumption only for an i64 argument.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
; which reports "Source is more defined than target". Without --global-isel,
; the call saves %p, but the check may time out.
;
; found in SLPVectorizer/X86/vector-call-nonpow2-revec.ll, revec_tanhf_def_attrs

declare float @g(float returned)

define void @f(float %a, ptr %p) {
  %v = call float @g(float %a)
  store float %v, ptr %p
  ret void
}
