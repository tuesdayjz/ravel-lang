# Changelog

## Unreleased

- Integrate the Hindley–Milner type checker into the run pipeline, with
  `--check`, `--dump-types`, and `--no-type-check`.
- Report parse errors with file/line/column and a source excerpt; type errors
  now carry the position of the definition or top-level expression.
- Add `--max-steps` to bound interaction-net reduction and handle Ctrl-C
  with a clean diagnostic (exit status 130).
- Add type-checker tests and document the type system in `TYPE_SYSTEM.md`.
- Track planned work in `TODO.md`.

## 1.0.1 (2026-08-09)

- Initial release
