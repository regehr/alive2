define i1 @f(half %a, half %b) #0 {
  %r = call i1 @llvm.experimental.constrained.fcmp.f16(half %a, half %b, metadata !"ole", metadata !"fpexcept.ignore")
  ret i1 %r
}
attributes #0 = { strictfp "target-features"="+zfh,+zfa" }
