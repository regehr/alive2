; originally fpexcept.strict, which backend-tv now rejects (FP exceptions
; aren't modeled). with fpexcept.ignore llc folds the operation away, so
; this keeps llc's original assembly to keep testing its instructions
; Function Attrs: strictfp
define i32 @_ZN3povL13Inside_HFieldEPdPNS_13Object_StructE() #0 {
entry:
  %0 = call double @llvm.experimental.constrained.ceil.f64(double 0.000000e+00, metadata !"fpexcept.ignore") #0
  ret i32 0
}

; Function Attrs: nocallback nofree nosync nounwind willreturn memory(inaccessiblemem: readwrite)
declare double @llvm.experimental.constrained.ceil.f64(double, metadata) #1

attributes #0 = { strictfp }
attributes #1 = { nocallback nofree nosync nounwind willreturn memory(inaccessiblemem: readwrite) }