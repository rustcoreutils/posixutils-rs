/*
 * DejaGnu-style inline diagnostic verification for invalid member designators.
 */
struct Pair {
    int a;
    int b;
};

struct Pair bad_field = { .missing = 1 }; /* error: "no member" */
