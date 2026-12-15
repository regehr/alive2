define half @f(i1 %c, half %a, half %b) "target-features"="+fullfp16,+bf16" {
  %r = select i1 %c, half %a, half %b
  ret half %r
}
