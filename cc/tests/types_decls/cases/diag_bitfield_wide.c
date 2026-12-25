/*
 * DejaGnu-style inline diagnostic verification for oversized bit-field width.
 */
struct WideBf {
    int wide : 65; /* error: "exceeds type size" */
};
