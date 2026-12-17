# General TODO and future implementation notes

## Translations

* Standard OS error texts must be translated
* Clap error messages must be translated

## Other items

**make**: posixutils' standard is to _not_ use the src/ directory that
is standard for Rust binaries.  Update `make` to remove the src/
directory by moving files within the repo.


**Audit tags in source**: comments and test names across the tree still
carry audit-finding tags (`audit #83`, `Audit #7`, `#P6`, `#S9`).  A
tag means nothing to a reader without the audit it came from.  Investigate
which are bare tags and which are load-bearing names (C defect-report
numbers, upstream test names), then remove the bare tags, stating in
words what each comment means.

**Regex word boundaries off glibc**: Apple's `regcomp` without
`REG_ENHANCED` does not take `\<` and `\>`, which POSIX requires in ex
and vi regular expressions, so they never match in vi on macOS.  And
where `regexec` cannot see the text before a search offset (macOS,
musl; `plib::regex::SEARCH_FROM_SEES_CONTEXT`), a word boundary at that
offset is judged as if a non-word character came before it, so `n`,
`?` and `:s///g` can match a word start inside a word.  Investigate:
(1) building plib's vendored musl regex, which already serves Windows
and reads before `rm_so`, on every non-glibc platform, which changes
regex behaviour for every utility there; or (2) translating `\<` and
`\>` to Apple's `[[:<:]]` and `[[:>:]]` in vi, which leaves the offset
problem.
