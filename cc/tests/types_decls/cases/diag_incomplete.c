/*
 * DejaGnu-style inline diagnostic verification for incomplete object and member types.
 */
struct S;
struct S bad_var; /* error: "storage size" */

struct A {
    void v; /* error: "incomplete type" */
};
