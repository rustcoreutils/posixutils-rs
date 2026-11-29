static int only_static(int x) { return x + 1; }
static int (*keep)(int) __attribute__((used)) = only_static;
