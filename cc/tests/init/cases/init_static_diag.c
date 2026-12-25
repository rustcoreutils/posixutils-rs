/*
 * DejaGnu-style inline diagnostic verification for non-constant static initializers.
 */
int runtime_val(void);

int bad_static = runtime_val(); /* error: "not constant" */
