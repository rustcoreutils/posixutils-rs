# Welcome to the Project :)

## How to Contribute: Issues, Not Pull Requests

**This project accepts contributions via GitHub Issues exclusively.** We do not accept Pull Requests.

### Why Issues Instead of PRs?

PRs are not scalable in the age of AI, and are typically recreated or rewritten, leading to duplication of effort.

- **PRs lose context**: A pull request shows *what* changed, but not *why* or *how* decisions were made. The AI prompts, design discussions, and iterative refinements that produced the code are invisible.
- **PRs are hard to review**: AI-generated PRs tend to be large, touching many files, making thorough review impractical.
- **Issues preserve context**: A well-written issue captures the problem, expected behavior, examples, and constraints—everything both humans and AI agents need to produce a good solution.

### What Makes a Good Issue?

The more context you provide, the better the result. Include:

- **Problem description**: What's wrong, or what's missing?
- **Expected behavior**: What should happen?
- **Actual behavior**: What happens instead? (for bugs)
- **Example output**: Paste terminal output, error messages, stack traces
- **Reproduction steps**: Commands to reproduce the issue
- **System info**: Output of `uname -a`, Rust version, etc.
- **POSIX spec references**: Link to relevant POSIX documentation
- **Test cases**: Input files, expected output files
- **Feature rationale**: Why is this feature needed? What use cases?

In other words, everything that made an RFE, feature req or bug report great in the pre-AI world still applies today.

### Contribution Types

All contributions are welcome via issues:

- **Bug reports**: Describe the bug with reproduction steps and expected behavior
- **Feature requests**: Describe the feature and its use cases
- **POSIX compliance issues**: Reference the spec, show non-compliant behavior
- **Documentation improvements**: Describe what's unclear or missing
- **Test case suggestions**: Provide input/output examples for testing

---

There are several ways to contribute to posixutils-rs:

* coding
* writing tests
* writing documentation
* testing, especially POSIX compliance testing

### Quick start

Requires Rust 1.88.0 or later.  Targets Linux and macOS; a subset of crates
also builds on Windows (see [WINDOWS.md](WINDOWS.md)).

```bash
cargo build --release              # always the full workspace, no -p
cargo test --release               # all tests; more than 15 minutes on some hosts
cargo test --release -p posixutils-SOMECRATE   # one crate
cargo clippy --all-targets         # must be warning-free, as in CI
cargo fmt --all -- --check         # must pass, as in CI
```

### Continuous integration

The Rust workflow runs on pull requests, pushes to `main` and `v*` tags.
Use **Run workflow** to test a branch before opening a PR. The native
jobs use the committed lockfile. Weekly coverage also runs the extended
c17 matrix with IR verification, Clang and AArch64 emulation required.
Container PR jobs build and smoke-test both architectures. Publishing
runs after successful Rust push checks on `main` or directly on `v*` tags.

### Source layout

Workspace crates by category: `text/`, `fs/`, `process/`, `awk/`, `sh/`,
`make/`, `editors/`, and others; `Cargo.toml` `members` is the full list.
Shared code is in `plib/`, race-free file tree walking in `ftw/`, and the C
compiler in `cc/` (see [cc/README.md](cc/README.md)).

### For Maintainers: Commit Standards

1. Separate logical changes into separate commits.  For example, bug fixes
   and new features should be separate commits.
2. All commits should pass tests.  This keeps `git bisect` working.
3. All code must be **copyright clean**:  either freshly written,
   or copied from source code with a compatible open source license.

### CLI utility and Rust style guidelines

1. `cargo fmt` is required.
2. Ideal goal:  **Each utility should look like a standard Rust CLI program.** 
   Small, lightweight utility with command line processing,
   core algorithm, and zero external crate dependencies.
3. "only std"  When an external crate is required, avoid mega-crates.  Prefer
   std-only, or tiny crates that perform a single, lightweight function.
   The workspace's standard set is `clap`, `libc`, `regex` and `chrono`.
   We follow dependency versions upwards.  A version requirement names only
   the major version (`regex = "1"`, `libc = "0"`, including for 0.x crates),
   never a minor or micro version; `Cargo.lock` records what was tested.
   When a newer release breaks the build, fix our code rather than pinning
   the old version.
4. Correctness, readability, performance, in that order.
   Code should be readable by unfamiliar developers.  Avoid dense,
   uncommented code.
5. Write small functions. Break up large functions.
   The compiler can inline as needed.
6. **No `#[allow(dead_code)]` markers.**  Code should compile without warnings.
   If code is unused, delete it.  If code is only used in tests, use `#[cfg(test)]`.

### Testing, POSIX compliance and programmatic goals

* POSIX compliance
* Full integration test coverage
* Support widely used GNU/BSD extensions
* Race-free userland.  (See `ftw` internal crate.)
* Push small crates out:  Create tiny, light-dep crates from common
  functionality (such as Lex or Yacc file parsing), and publish via cargo.
  Remove from main posixutils tree and set of crates.
* If a system has an OS-specific feature that _must_ be
  exposed through a given utility, do so.

### Testing and Bug Reporting: Info to provide in GH issue

* Include information about your system (`uname -a`) in every issue.
* Provide any input data can that be used to reproduce the bug.
* Provide any error output from the utility.
* Describe expected results:  What did you expect to happen, and did not?

### Writing tests

* Test pattern:
	1. Pre-generate input data files.
	2. Run system OS utility on input data files,
	   generating known-good output.
	3. Store input and output in-tree, as known-good data.
	4. Write a TestPlan that executes our utility, using
	   static input data, and compares output with
	   static output data (OS reference data).
* Use plib's TestPlan framework for integration tests.
* Integration test harness should ONLY contain `mod` statements.
  Test logic is in $module/tests/$category/mod.rs files.
* Only "quick" tests should be run automatically in `cargo test`
* Longer tests, or tests requiring root access, go behind the
  `posixutils_test_all` and `requires_root` feature flags (see README
  "Testing").

