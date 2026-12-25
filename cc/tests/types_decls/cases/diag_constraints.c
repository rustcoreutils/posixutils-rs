/*
 * DejaGnu-style inline diagnostic verification for C17 declaration constraints
 * diagnosed during parsing.
 */
struct DupMember {
    int x;
    int x; /* error: "duplicate member" */
};

_Static_assert(1 == 2, "must fail"); /* error: "must fail" */
