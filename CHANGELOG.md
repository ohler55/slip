# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.6.3] - unreleased
### Fixed
- Instance load form now handles symbol and list slot values correct with a quote.
- `progn` now supports the `return-from` and `return` functions.

## [1.6.2] - 2026-12-02
### Added
- Added a well ordered set, WOS. It uses fixnum keys.

### Fixed
- The `princ` function no longer quotes an empty string.
- Panics when in a package that does not include *repl-debug* no longer exits.
- `crypto-hash` now returns the digest of the data. It was returning the data
  followed by the digest of empty input.
- `format` now handles whole number with exponent without a panic.
- String printing with `*print-readably*` now allows `\n` to be a real
  return character to improve load-form output.
- Support for `:load-form` methods on flavors added and implemented in
  the bag-flavor.
- Added the missing optional argument for the `gethash` function.

## [1.6.1] - 2026-10-25
### Fixed
- Updated multiple functions such as `assoc` to accept `nil` as a valid argument.

## [1.6.0] - 2026-10-24
### Added
- REPL editor keys can be rebound with the `repl-bind-key`, `repl-unbind-key`,
  `repl-key-binding`, and `repl-key-actions` functions. User bindings are kept in
  `*repl-key-bindings*` and saved in the config file.
- Terminal keys can be bound by name: `<up>`, `<down>`, `<right>`, `<left>`,
  `<home>`, `<end>`, `<insert>`, `<delete>`, `<prior>` (`<pageup>`), `<next>`
  (`<pagedown>`), `<f1>`-`<f12>`, and `S-<tab>` (`<backtab>`), with `C-` and
  `M-` modifiers such as `C-<right>` and `C-<delete>`. A name binds every
  sequence commonly sent for the key and raw sequences such as `"M-[1;5C"`
  still work. Other than the arrows and `S-<tab>` these keys have no default
  bindings. The new `form-begin`, `form-end`, and `delete-forward` actions are
  available for them, for example `(repl-bind-key "<delete>" 'delete-forward)`
  makes Delete delete one forward without exiting.

### Changed
- The REPL editor no longer pauses 50ms after each read of terminal input.
- In the REPL editor M-O (alt-O) is now a prefix for the terminal keys so M-O
  followed by another key is reported as that undefined pair instead of M-O
  alone being undefined.

### Fixed
- REPL editor keys typed while the terminal is answering a cursor position
  query are no longer lost, and a late answer, or one split across reads,
  is no longer read as keys. The editor also no longer waits forever if the
  terminal does not answer.
- REPL editor input read quickly after other input is no longer overwritten
  while waiting to be processed.
- A C-y paste longer than 32 bytes no longer fails with an index out of
  range error.
- Exiting the REPL editor no longer hangs when keys typed ahead fill the
  key queue.
- REPL completion list navigation with up in a single column list now wraps to
  the last word.

## [1.5.1] - 2026-08-29
### Added
- Added `gi:copy-stream-to-stream` function.
- Added `cl:read-sequence` function.
- Added C-y to the REPL to be the same as the system paste. Mac only.
- Added `gi:remove-all` function.

### Changed
- Updated the go version to v1.27 and fixed the zip test that failed as a result.

### Fixed
- Paste-ing multiple line text into the REPL no longer trims lines.
- An ASDF file listed when starting slip correctly fetches and loads the system in the file.
- Setting `*repl-editor*` no longer adds two entries to the slip config.lisp file.
- `cl:write-sequence` now supports `octets`.
- Delete word and to end of line now copy to the clipboard.
- The `bag:make-bag` function now does a deep copy if a bag is provided as an argument.
- The `bag:bag-write` function uses the locally scoped `*standard-output*` if `t` is provided as the destination.
- Fixed some spelling errors in the descriptions.
- Fixed provenance column offset calculations for the first line of a file.
- Fixed cover.lisp coverage displays and simplified the colorization code.
- Fixed Instance `self` masking on recover from panic in a method.
- Fixed `:init` inheritance order bug.
- values with a `nil` first element is now treated as nil in conditions such as `if` and `cond`.

## [1.5.0] - 2026-06-26
### Added
- Added `:header-set` and `:header-add` methods to `http-response-writer-flavor`.
- Added `gi:*app-args*`.
- Added `gi:process` flavor.
- Added `gi:find-process` function.
- Added `gi:command` flavor.
- Added `gi:make-command` function.
- Added `gi:load-system` function.
- Added support for shebang at the start of a file.
- Added support for ASDF style system component definitions.
- Added `gi:getcwd` function.
- Added `gi:chdir` function.
- Added `net:available-port` function.
- Added support for function provenance and coverage. This includes the global variables:
  - `*provenance*` for turning on function provenance collecting
  - `*coverage*` for collecting coverage data.
  - `*stack-trace-provenance*`, `*stack-trace-function*`, and
    `*stack-trace-full-filenames*` for controlling stack trace displays.
- Added then slipr application. slipr is used with shebang (#!) to run
  lisp code by adding `#!/usr/bin/env slipr` as the first line in a
  .lisp file.
- Added cover.lisp that displays coverage data from a save coverage file in the lisp directory.
- Added `gi:string-append` function.
- Added the `net:url-flavor` and `net:parse-url` for parsing URLs.

### Fixed
- The CompileList function now correctly handles package prefixes.
- More robust concurrency protection on package access.
- Fixed structure slot accessor issue.
- Flavors required-methods now waits until make-instance to detect missing methods.
- The `terpri` function now allows shadowed `*standard-output*` to be used.
- Package private functions no longer need to be exported (in most cases).

## [1.4.1] - 2026-05-14
### Fixed
- Fixed assert-equal ansi check for different length strings.
- Fixed reading characters '{' and '}'.
### Added
- Added the `bind` function for local variable binding in test suite setup functions.
- Test filters can now included regular expressions by bracketing the
  string with a '/' character. Some restrictions apply.
- Added then `parse-time` function.

## [1.4.0] - 2026-04-21
### Fixed
- Allow % and $ in symbols.
- `find-class` now considers package prefix such as `'flavors:vanilla-flavor`.
- The last line of some popup help documentation is no longer cut off.
- Windows compatibility issues fixed for `file-author` and `send-signal`.
- Stack trace is now printed on error in non-interactive mode.
- Fixed issue with `random-state`.
### Added
- Added `-b` command line option with binding to `$@` and `$<n>` where <n> is the argument position.
- The `bag-scan` function to scan a `bag` and call a function on each node in the data.
- The `load-bag` function to load a `bag` from a file.
- The `each-bag` function to read multiple JSON documents from a stream or file.
- Added `synchronizedp` function for instances.
- Added `set-synchronized` function for instances.
- Added `make-mutex` and `with-mutex-lock` functions.
- `class-supers` now supports structs and any other class.
- `class-precedence` now supports structs and any other class.
- Tab completion now support package name prefixes.
- Added `bag-get-all` function.
- Added support for emacs swank/slime. Contributed by Joe Duhamel.

## [1.3.1] - 2026-01-05
### Fixed
- Renamed pkg/generics/aux.go to pkg/generics/uax.go to satisfy
  Windows restrictions on file paths.

## [1.3.0] - 2026-01-05
### Added
- Added the `discover-json` function to match the latest OjG discover package.
- Added `defstruct` and structures.
- Prepared for public release.

## [1.2.0] - 2025-09-06
### Added
- Add CLOS implementation.
- Added generics.

## [1.1.0] - 2025-06-23
### Added
- Added better pretty printing.
- Added stand alone application builder with `make-app` function.
- Added `snapshot` function that save a snapshot of the current state with some limitations.

## [1.0.2] - 2025-04-28
### Added
- Added plugin test.

## [1.0.1] - 2025-04-27
### Changed
- Updated OjG to v1.26.4

## [1.0.0] - 2025-04-27
### Added
- Added support for bit and byte functions.

## [0.9.9] - 2025-01-18
### Changed
- Updated OjG version to v1.26.1.
- Added support for OjG jp.Path script procedures.

## [0.9.8] - 2024-12-01
### Added
- The _select_ function now supports more cases and all channel types.

## [0.9.7] - 2024-11-26
### Added
- Added functions:
  - time-after
  - time-ticker
  - time-unix
  - time-elapsed
  - time-add
  - time-components
  - time :describe
  - unix-time
  - select
- Added methods to the time class which now can be a target of the _send_ function.

## [0.9.6] - 2024-11-08
### Added
- Added functions
  - case
  - ecase
  - map
  - merge
  - nreconc
  - progv
  - reduce
  - revappend
  - slot-boundp
  - slot-exists-p
  - slot-makunbound
  - slot-missing
  - slot-value
  - the
  - with-input-from-string
  - with-open-stream
  - with-output-to-string

## [0.9.5] - 2024-10-11
### Added
- Sockets added.

## [0.9.0] - 2024-04-26
### Changed
- Still under development.

## [0.8.0] - 2023-12-05
### Changed
- Package funcs, vars, and lambdas are now private with mutex protected access.
### Added
- Added a xml package.

## [0.7.1] - 2023-11-10
### Fixed
- Numerous fixes to the test package.

## [0.7.0] - 2023-11-05
### Fixed
- Multiple bug fixes and enhancements.

## [0.5.0] - 2023-04-28
### Added
- Initial release.
