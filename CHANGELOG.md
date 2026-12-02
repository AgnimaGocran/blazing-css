# Changelog

## [Unreleased]

### Fixed

- Responsive arrays were useless: `max-width` media queries were emitted in
  ascending breakpoint order, so at any width ≤ the widest breakpoint the last
  (desktop) rule won the cascade and the phone value was never applied.
  Queries are now emitted widest → narrowest (plus the >last fallback), so the
  narrowest matching rule wins. Added a regression test.


Media queries don't support CSS custom properties, so the previously
generated var(--bp-*) breakpoints were ignored by browsers.

### Fixed
- Refactor media query formatting to use iterator chains
- Remove dead get_bp_name helper
- Add known limitations section to README

## [0.1.13] - 2026-05-22

### Added
- Support for CSS keyframes
- Nested pseudo-classes and pseudo-selectors
- CSS blocks and attributes normalization from macro
- Support for different folders/files as outputs
- Breakpoints support
- Version output on startup

### Fixed
- Important fixes for hash calculations
- Fixed hash computation bugs
- Changed `$` sign to `@` for variable syntax
- Support for `$crate` syntax to explicitly specify target crate
- Project creation from workspace when using `$crate` syntax
- Handling of paths starting with `/` (from empty shell variables)
- Path handling bugs
- Fatal error fix during style rendering

### Changed
- Binary name changed to `bzc`
- Various internal improvements and refactoring

## [0.1.12] - Previous versions

Initial release of blazing-css - a CSS preprocessing tool for Rust projects.
