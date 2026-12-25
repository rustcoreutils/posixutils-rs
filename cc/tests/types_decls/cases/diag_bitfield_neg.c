/*
 * DejaGnu-style inline diagnostic verification for negative bit-field width.
 */
struct NegBf {
    int neg : -1; /* error: "non-negative" */
};
