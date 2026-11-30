define ptr @src(ptr %p) {
  %v = load volatile ptr, ptr %p
  %w = load volatile ptr, ptr %v
  ret ptr %w
}

define ptr @tgt(ptr %p) {
  %v = load volatile ptr, ptr %p
  %w = load volatile ptr, ptr %v
  ret ptr %w
}
