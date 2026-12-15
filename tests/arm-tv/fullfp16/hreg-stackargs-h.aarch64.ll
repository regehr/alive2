define half @f(half %a0, half %a1, half %a2, half %a3, half %a4, half %a5, half %a6, half %a7, half %a8, half %a9) "target-features"="+fullfp16,+bf16" {
  ret half %a9
}
