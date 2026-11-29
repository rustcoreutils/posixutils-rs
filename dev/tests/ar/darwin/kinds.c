int common_sym;
__attribute__((visibility("hidden"))) int hidden_sym = 1;
__attribute__((weak)) int weak_sym = 2;
extern int undefined_sym;
int use_undef(void) { return undefined_sym; }
