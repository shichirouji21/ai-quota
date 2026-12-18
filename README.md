# Nokori Meter

`nokori` shows how much of your AI allowance is left: the usage windows of
OpenAI Codex, the quotas of GitHub Copilot, and the windows and personal
spend of Claude. It reads them through the logins the vendors' own tools
already hold, never logs in itself, never refreshes a credential, and never
sends anything that could start a model turn.

<!-- rename -->
> The repository is still at `github.com/shichirouji21/ai-quota`. Its move
> to `github.com/shichirouji21/nokori-meter`, which the commands below use, is
> a pending step; until it is done, replace `shichirouji21/nokori-meter` with
> `shichirouji21/ai-quota`.

## What it reports

| Provider | Metrics |
| --- | --- |
| Codex | the five-hour (or daily) window and the weekly (or monthly) window, as used percentages with their reset times; a reached limit when Codex reports one |
| GitHub Copilot | premium requests and other metered quotas, as used and remaining amounts with the reset date; unlimited quotas are listed in JSON |
| Claude | the five-hour window (or "not applicable" when the login has none), the weekly window, the Fable weekly window (a limit inside the weekly allowance, never in addition to it), other scoped weekly windows, and one person's spend with its limit |

A value is shown only when the vendor reported it. Otherwise the metric is
`not_applicable` (known not to exist for this login), `unknown` (the source
answered without it) or `unavailable` (the source failed), with a reason
code. Missing data is never shown as 0 %, $0 or unlimited.

## Usage

```sh
nokori                    # human output
nokori --compact          # one line per provider
nokori --statusline       # one self-describing line for status bars and scripts
nokori --json             # JSON, schema_version 2
nokori --provider claude  # only one provider: codex, copilot or claude
nokori --no-cache         # neither read nor write the cache
nokori --debug            # per-source status, reason codes, cache use and timing on stderr
nokori --version
nokori --help
```

Exit status: 0 when at least one requested provider answered, 1 when none
did, 2 for invalid arguments or configuration (nothing is contacted then).

Every format, the reason codes and the JSON members are specified, with
examples that the test suite checks byte for byte, in
[docs/output-contract.md](docs/output-contract.md). A status line looks like
this:

```text
codex 5h:27% wk:59% | copilot premium:12% | claude 5h:n/a wk:54% fable:12% spend:$41.28/~$100.00
```

Each cell names its provider and each value names its metric, so switching
a provider or a metric off never shifts the meaning of what remains.

## Configuration

The file is optional: `$XDG_CONFIG_HOME/nokori-meter/config.toml` when
`XDG_CONFIG_HOME` is an absolute path, otherwise
`~/.config/nokori-meter/config.toml`. Without it every provider and every
metric is on, and Claude's `mode` is `auto`.

<!-- example: config -->
```toml
[providers.codex]
enabled = true
five_hour = false
weekly = true

[providers.copilot]
enabled = true
premium_requests = true
other_quotas = true

[providers.claude]
enabled = true
mode = "auto"
five_hour = false
weekly = true
fable_weekly = true
other_weekly = true
spend = true

[providers.claude.billing]
admin_key_env = "NOKORI_ANTHROPIC_ADMIN_KEY"
user_id = "user_01ExampleUser"
monthly_budget_usd = "100.00"
```

- A disabled provider is not contacted at all: no process, no file read, no
  request. A disabled metric is left out of every format.
- `mode` is one of `auto`, `subscription`, `enterprise`, `console`:
  - `subscription`: the stored Claude Code subscription login, without
    asking `claude auth status`; spend comes from that login's usage
    credits.
  - `enterprise` or `console`: spend comes from admin billing of that kind
    (below); the windows still come from the login.
  - `auto`: admin billing when `billing.admin_key_env` is set, its kind told
    by the key (`sk-ant-admin01-` Console, `sk-ant-api01-` Enterprise);
    otherwise the login's usage credits.
- `billing.admin_key_env` names an environment variable that holds the admin
  key. The key itself is never written in the file; a value that looks like
  a key is rejected.
- `billing.user_id` is the person whose spend is read (`user_...`). It is
  required for admin billing; nokori does not guess it from the login.
- `billing.monthly_budget_usd` is a local, informational budget in US
  dollars, as a decimal string. It is compared with spend only when the
  provider reports no enforced limit, the spend is in USD and covers the
  calendar month. It is never sent anywhere and never enforced.
- Unknown tables and keys, wrong types and invalid values are errors with
  the file, the position and the key; `--provider` naming a disabled
  provider, nothing enabled, or a provider with every metric off are errors
  too. They exit with status 2.

## Providers and what they need

**Codex.** The `codex` command on `PATH`, logged in. nokori starts
`codex app-server --stdio` and sends exactly three messages: `initialize`,
`initialized` and `account/rateLimits/read`. It never starts a thread or a
turn. The exchange has 15 seconds.

**GitHub Copilot.** The `gh` command on `PATH`, logged in (`gh auth login`).
nokori runs `gh api /copilot_internal/user`. That endpoint is not documented
by GitHub and may change. An account without Copilot access is shown as
`not_applicable` (`no_copilot_access`).

**Claude, windows and the login's usage credits.** A Claude Code
subscription login (Pro, Max, Ultra, Team or Enterprise seat). On a cache
miss nokori asks `claude auth status --json` which login is active (so
`claude` must be on `PATH`, except with `mode = "subscription"`), checks it
against the account in `~/.claude.json`, reads the stored token (on macOS
from the Keychain item Claude Code uses, elsewhere from
`~/.claude/.credentials.json`) and sends one request, `GET
https://api.anthropic.com/api/oauth/usage`. The token is never refreshed; an
expired one is reported with the advice to open Claude Code. macOS may ask
once whether `security` may read the Keychain item. With `CLAUDE_CONFIG_DIR`
(or `CLAUDE_SECURESTORAGE_CONFIG_DIR`) set, nokori reads only the Keychain
item that Claude Code derives from that directory, never the default one
(the name is derived as the program of Claude Code 2.1.334 does it; it was
not observed with a second login); when such a variable is set but empty, no
item is read and the credential is reported as unavailable. A login by API
key or another method makes the windows `not_applicable`.

**Claude, admin billing.** For an organization's own spend data, per person:

- Claude Enterprise: an Enterprise Admin API key with the
  `read:spend_limits` scope. nokori reads the member's effective monthly spend
  limit and spend so far (`GET /v1/organizations/spend_limits/effective`).
- Claude Console (API pay-as-you-go): a Console Admin API key
  (`sk-ant-admin01-`). nokori reads the person's cost this month
  (`GET /v1/organizations/analytics/cost`, a beta endpoint). The provider
  sets no personal limit here; the local budget is the comparison.

Every request carries `billing.user_id` as its filter, and every row of the
answer must belong to that user, or the result fails as
`attribution_mismatch`. Organization totals are never shown as personal
spend. A Console Admin key belongs to the organization and can reach
write-capable APIs: nokori only ever sends GET, but the key in your
environment is powerful.

## Data freshness and the cache

Results are cached under `$XDG_CACHE_HOME/nokori-meter/` (otherwise
`~/.cache/nokori-meter/`): the directory is created with mode 0700, each
entry is written as a new 0600 file and renamed into place. An entry is used
only for the login that produced it (for Claude: the account, organization
and plan, the mode, the environment variables that change the login, and
the state of the stored credential; for Codex and gh: their stored login
file; for admin billing: the key, the user and the mode), and only while it
is fresh: 45 seconds for the login-based sources, 15 minutes for admin
billing. A run served entirely from the cache
sends no request and starts no vendor tool. On macOS with Claude enabled it
still starts one `security` call per run, which reads the modification date
of Claude Code's Keychain item (not its secret) to tell whether the stored
login changed. Failures are not cached, except that
a rate-limited source (HTTP 429) is not asked again within its period.
`--no-cache` neither reads nor writes the cache.

Console cost is delayed data: it is labelled with the export's refresh time,
usually a few hours behind and sometimes a day. Enterprise spend may read
zero while its reading is unavailable; a zero carries that note.

The whole run has a deadline of 20 seconds; a source that has not answered
by then is cut, and every program nokori started is stopped and reaped
within about two seconds more.

## Credentials and safety

- nokori uses the vendors' own stored logins and the environment variable
  you name for an admin key. It has no login flow and never writes, copies
  or refreshes a credential.
- Tokens and the admin key exist only in memory and in one HTTP header; they
  are never on a command line, in output, in `--debug`, in an error or in the
  cache.
- No text of a vendor's answer or error reaches the output: failures are
  shown as reason codes with nokori's own messages, and labels from a vendor
  appear only when they are short plain tokens.
- HTTP is GET only, to `api.anthropic.com` only, with certificate
  verification, no redirects, a 1 MiB bound and a 10-second deadline for
  connecting, the TLS handshake and the answer. Resolving the host name
  cannot be interrupted; it is bounded only by the run's 20-second
  deadline.
  Trusted certificates come from `SSL_CERT_FILE` when set, otherwise from
  `NOKORI_CA_BUNDLE` (the Nix package sets it to its own CA bundle),
  otherwise from the system bundle; a variable that names no usable
  certificates fails closed. Proxy settings from the environment are not
  used.
- The configured admin key variable is removed from the environment of every
  program nokori starts.

## Install with Nix

Run it once:

```sh
nix run github:shichirouji21/nokori-meter -- --version
```

Install it into your profile:

```sh
nix profile install github:shichirouji21/nokori-meter
```

As a flake input of a system or home configuration:

```nix
{
  inputs.nokori-meter.url = "github:shichirouji21/nokori-meter";

  # then, for example in a home-manager module:
  # home.packages = [ inputs.nokori-meter.packages.${pkgs.system}.default ];
}
```

From a checkout:

```sh
nix build
./result/bin/nokori --version
nix run . -- --help
```

The flake exports `packages.default`, `apps.default`, `devShells.default`
and `checks.default` for `aarch64-darwin`, `x86_64-linux` and
`aarch64-linux`. The package does not bundle `codex`, `gh` or `claude`:
they hold your logins and stay yours to install and update.

## Use in a status bar or script

`--statusline` prints one line of printable ASCII whose cells and values
are labelled, and `--json` prints a versioned document (`schema_version` 2).
Both are specified in [docs/output-contract.md](docs/output-contract.md);
any bar, widget or script can poll them. The cache absorbs frequent polling:
a run every 15 seconds asks the vendors at most every 45 seconds.

For example, a Waybar custom module:

```jsonc
"custom/nokori": {
  "exec": "nokori --statusline",
  "interval": 15
}
```

## Limits

- Admin billing (Enterprise spend limits and Console cost) is built and
  tested against the documented request and response shapes only; no admin
  request was made against a real organization. It needs `billing.user_id`:
  nokori does not match the login to a billing user by itself.
- Claude's answer was observed live for one Ultra login only. The shapes for
  Pro, Max, Team and Enterprise logins come from earlier samples; anything
  unrecognized is shown as `unknown`, never guessed. Whether an Ultra account
  is verified cannot be read; "no five-hour limit" is shown only when the
  answer lists the login's limits and none of them is a five-hour one.
- Copilot quota data could not be checked live: the account available had no
  Copilot access. The quota shape rests on samples from September 2026, and
  GitHub's move to billing by AI credits may have changed the names used.
  GitHub's documented billing endpoints are not a substitute: they cover only
  plans bought by the user, report usage without allowance or reset, and
  likely need a token that `gh auth login` does not give.
- The program was run against the real vendors on macOS (Apple silicon)
  only. On x86_64 Linux it is built and its test suites run in CI;
  `aarch64-linux` is exported by the flake but neither built nor tested
  here; `x86_64-darwin` is not exported.
- Converted currencies for Enterprise spend: USD, EUR, GBP, CAD, AUD, NZD,
  CHF, SEK, NOK, DKK, SGD, HKD, CNY, INR (two decimals) and JPY, KRW (none).
  Spend in any other currency is shown as `unknown` (`unsupported_currency`).
  Console cost is in US dollars only. The local budget is in US dollars.
- Console cost counts usage attributed to the person: their personal keys and
  their Claude Code sign-ins. Usage through a legacy workspace key, which is
  not linked to a person, is not counted as anyone's personal spend.
- In the first hour of a month, Console cost has no data for the new month
  yet.
- The Admin API is not available to organizations on the claude.ai Team plan;
  an individual Console account must first set up an organization to create
  an Admin key; Console cost is not available under HIPAA readiness; the
  Enterprise spend limits answer that a Console organization is not
  supported (nokori then advises `mode = "console"`).
- Claude windows need an unexpired stored login. nokori never refreshes it:
  after a long idle time, open Claude Code once.
- `claude auth status` is a run of Claude Code; reading its program suggests
  that it may be counted in Claude Code's own usage statistics. This is a
  reading of the program, not a measurement.
- A change of login method that leaves no local trace (for example, a key
  added to Claude Code's own settings file) shows within one cache period
  (45 seconds).
- When nokori itself is killed, it cannot stop the programs it started; a
  program that leaves its process group is not stopped either.
- Vendor tools may rewrite their own stored login when asked for status or
  quota; that is their behavior, not nokori's.

## Upgrading from ai-quota

`nokori` replaces the `ai-quota` command. What changed:

- The command is `nokori`, the package `nokori-meter`, the version 1.0.0.
- The status line is self-describing (`codex 5h:27% wk:59% | ...`) instead of
  the positional `|a|b|c|`; scripts and bars that parse it must change.
- JSON is `schema_version` 2: no `raw` provider data, money as exact decimal
  strings, typed absences instead of missing or zero values, Claude's dollar
  pool as a `spend` object instead of a `credits` quota, all instants in UTC.
- Exit status 2 also for configuration errors, `--provider` on a disabled
  provider, nothing enabled, and a provider with every metric off.
- Failures show reason codes and nokori's own messages; the last line of
  `gh`'s error output and Codex's error messages are no longer shown, also
  not with `--debug`.
- Configuration lives in `~/.config/nokori-meter/`, the cache in
  `~/.cache/nokori-meter/`. The old cache in `~/.cache/ai-quota/` is never
  read or migrated; delete it when you like.
- The `claude -p /usage` fallback (and its terminal capture), the fallback to
  a usage snapshot in `~/.claude.json`, and `claude --version` are gone; the
  usage request identifies itself as `nokori-meter/1.0.0`.
- A Copilot quota without a reported percentage is computed from its amounts
  or shown as unknown, never as fully used. A date without a time (Copilot's
  reset date) is read as 00:00 UTC.
- A Team seat's usage-credit amount is shown as spend, marked as not verified
  to be personal.
- The run has a real deadline of 20 seconds (plus the time to stop programs)
  instead of the nominal 15 seconds.
- Proxy settings from the environment are no longer used.
- The Nix package no longer puts `gh` on the program's `PATH`; install `gh`
  yourself, as you do `codex` and `claude`.
- Unlimited quotas are listed only in JSON.

## Development and tests

```sh
nix develop -c cabal build all --offline
nix develop -c cabal test all --offline --test-show-details=direct
nix flake check -L
```

The development shell provides GHC and cabal-install from the flake's pinned
nixpkgs; the Haskell dependencies come from the same package set, so the
build needs no package index (`--offline`). The tests are offline and
hermetic: vendor programs are replaced by stub programs, HTTP by loopback
servers with test certificates, and nothing reads your real logins,
Keychain, configuration or cache.

The source is split into pure modules (configuration, selection, money,
time, normalization of each vendor's answer, rendering) and three seams that
touch the outside: processes, HTTP and files.

## License

MIT, see [LICENSE](LICENSE).
