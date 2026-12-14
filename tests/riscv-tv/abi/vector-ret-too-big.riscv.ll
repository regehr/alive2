; ERROR: Unsupported Function Return: a <64 x i64> would be returned at
define <64 x i64> @f(ptr %p) {
  %v = load <64 x i64>, ptr %p
  ret <64 x i64> %v
}
