# Changelog

## 1.0.0 (unreleased)

Nokori Meter replaces ai-quota 0.1.0: the same three providers, rewritten
as a native Haskell program, `nokori`, built and installed with Nix.

### Added

- An optional configuration file, `~/.config/nokori-meter/config.toml`
  (or under `$XDG_CONFIG_HOME`), that switches each provider and each metric
  on or off; a disabled provider is never contacted.
- Claude: the weekly window, the Fable weekly window (shown as a limit inside
  the weekly allowance), other scoped weekly windows, and "not applicable"
  for the five-hour window of an Ultra login that has none.
- Claude: one person's spend with its limit: from the login's usage credits,
  from Claude Enterprise spend limits, or from Claude Console cost, the last
  two through an organization's admin key named by an environment variable;
  an optional local monthly budget, informational only.
- Typed absences (`not_applicable`, `unknown`, `unavailable`) with reason
  codes, and the output contract in `docs/output-contract.md`, whose examples
  the tests check byte for byte.
- A cache identity per login, so that a switch of account, organization or
  plan is never answered from another login's entry; a separate 15-minute
  period for admin billing.
- A real deadline for the whole run, after which every started program is
  stopped and reaped.

### Changed

- The command is `nokori` and the package `nokori-meter`.
- The status line names every provider and metric instead of positional
  cells; JSON is `schema_version` 2 (no raw provider data, money as decimal
  strings, instants in UTC, a `spend` object).
- Failures show reason codes and nokori's own messages, never a vendor's
  text, also with `--debug`.
- Configuration errors and impossible selections exit with status 2.
- Cache and configuration live under `nokori-meter`; the old cache is not
  read.
- Proxy settings from the environment are not used; trusted certificates come
  from `SSL_CERT_FILE`, `NOKORI_CA_BUNDLE` or the system bundle.
- The Nix package no longer bundles `gh`.

### Removed

- The Python package, its tests and its packaging.
- The `claude -p /usage` fallback and the fallback to a local usage snapshot.
