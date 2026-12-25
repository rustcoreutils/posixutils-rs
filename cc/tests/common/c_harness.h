/*
 * Shared named-subtest runner for new multi-case C integration tests.
 * Runs every subtest instead of stopping at the first failure, and reports
 * the exact failing subtest name, file/line, and failed condition on stderr.
 */
#include <stdio.h>

static int _c17_test_failures = 0;

#define C17_CHECK(cond)                                                     \
    do {                                                                    \
        if (!(cond)) {                                                      \
            fprintf(stderr, "FAIL %s:%d: %s\n", __func__, __LINE__, #cond); \
            return 1;                                                       \
        }                                                                   \
    } while (0)

#define C17_RUN(fn)                                                         \
    do {                                                                    \
        int _rc = (fn)();                                                   \
        if (_rc != 0) {                                                     \
            fprintf(stderr, "SUBTEST FAILED: %s (rc=%d)\n", #fn, _rc);      \
            _c17_test_failures++;                                           \
        }                                                                   \
    } while (0)

#define C17_SUMMARY() return _c17_test_failures ? 1 : 0
