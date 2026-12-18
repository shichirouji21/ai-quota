# Nokori Meter output contract

This document is the interface of `nokori`'s output: the four formats, the
`--debug` lines, the exit status and the codes that appear in them. Every
example below is produced by the test suite from fixed inputs and compared
byte for byte, so the examples are exactly what `nokori` prints.

The examples were rendered at 2026-12-17 12:00:00 UTC with the local time
zone set to UTC.

## Compatibility

- **JSON** carries `schema_version`. This document describes version **2**.
  Members may be added within a version; removing or renaming a member, or
  changing its type or meaning, increases the version. Version 1 was the
  unversioned output of the earlier Python tool `ai-quota` (see the README's
  upgrade notes).
- **Status line**: the grammar and the tokens below are stable; new metrics
  appear as new `label:value` items.
- **Human** and **compact** output are for people. Their wording and layout
  may change; scripts should use JSON or the status line.

## Common rules

- Providers appear in the order `codex`, `copilot`, `claude`. A provider that
  is disabled in the configuration, or excluded by `--provider`, does not
  appear at all.
- Metric selection happens once. Every format shows the same metrics: a
  metric switched off in the configuration appears in no format.
- A metric is either **reported** (it has a value) or carries exactly one
  typed absence. An absence is never shown as a number, as `0%`, `$0.00` or
  as unlimited.

| State | Meaning |
| --- | --- |
| `not_applicable` | Positively known not to exist for this login (for example, no five-hour limit on a verified Ultra login). |
| `unknown` | The source answered but did not report this metric. |
| `unavailable` | The source failed or is not configured; the reason code says why. |

- Metric ids:

| Metric | Switch in `config.toml` | Status-line label |
| --- | --- | --- |
| `codex.five_hour` | `providers.codex.five_hour` (windows of up to 24 hours) | `5h`, or `day` for a daily window |
| `codex.weekly` | `providers.codex.weekly` (longer windows) | `wk`, or `mo` for a monthly window |
| `copilot.premium_requests` | `providers.copilot.premium_requests` | `premium` |
| `copilot.other_quotas.<slug>` | `providers.copilot.other_quotas` | `<slug>` |
| `claude.five_hour` | `providers.claude.five_hour` | `5h` |
| `claude.weekly` | `providers.claude.weekly` | `wk` |
| `claude.fable_weekly` | `providers.claude.fable_weekly` | `fable` |
| `claude.other_weekly.<slug>` | `providers.claude.other_weekly` | `<slug>` |
| `claude.spend` | `providers.claude.spend` | `spend`, or `spend?` when the personal scope is not verified |

  A `<slug>` is made from the provider's own name for the quota or window
  (for Claude, the scope key of the limit):
  ASCII letters are lower-cased, digits are kept, every other character
  becomes `_`, runs of `_` collapse, leading and trailing `_` are dropped,
  the result is cut to 32 characters, and an empty result becomes
  `unnamed`; when two names give the same slug, the later ones get `_2`,
  `_3`, ... in the provider's order (Copilot: key order; Claude: the order
  of its list of limits). A slug that equals a fixed status-line label of
  the same provider is prefixed with `other_` in the status line. A
  derived Copilot quota's `name` (JSON, human and compact output) is its
  slug, for example `code_review`; a derived Claude window is named
  `weekly (<label>)`.

- Numbers: percentages are clamped to 0–100. Displayed numbers are rounded
  half to even: human output shows one decimal, compact output and the
  status line whole percentages, JSON at most two decimals. Money in JSON is
  an exact decimal string in major units with at least two decimals; human
  output, compact output and the status line show two decimals.
- Times: JSON instants are UTC, `YYYY-MM-DDTHH:MM:SSZ`. Human and compact
  output show the local `HH:MM` and the time left: `in 3d 2h`, `in 2h 31m`,
  `in 31m`, `now` (from 60 seconds before the instant to the instant itself)
  and `passed` (earlier than that).
- Bytes: output is UTF-8 whatever the locale. JSON and the status line are
  pure ASCII. Human output uses Unicode block bars (`███░░░░░░░`) only when
  stdout is a terminal and `TERM` is not `dumb`, and ASCII bars
  (`[###-------]`) otherwise; compact output separates items with ` · `.
- Text from providers never reaches the output. Labels taken from a
  provider (Claude's plan and model display names, Copilot's plan) appear
  only when they are short tokens of ASCII letters, digits, space, `.` and
  `-` (Copilot's plan may also be a lower-case slug with `_`); otherwise a
  generic label or `unrecognized` is shown. Codex plans come from Codex's
  closed set, anything else is `unrecognized`. Failures are shown as
  reason codes and nokori's own fixed messages.

## Human output (default)

One section per provider: a row per metric with a bar, the used percentage
and the reset time, then the plan and other provider facts. Unlimited quotas
are listed only in JSON. Fable's weekly
window is a limit inside the weekly allowance, never an amount on top of it.
Spend shows the amount, the provider's limit or the informational budget,
the billing period, the source, how old the data is, and the scope caveat
when the personal scope is not verified.

<!-- example: human -->
```text
NOKORI METER

Codex
  5h      ███░░░░░░░   27.0% used  reset 16:20 (in 4h 20m)
  weekly  ██████░░░░   59.0% used  reset 12:00 (in 3d 0h)
  plan    plus

Copilot
  premium_interactions █░░░░░░░░░   12.3% used  123 / 1000  reset 00:00 (in 14d 12h)
  plan                 business

Claude
  5h             not applicable: no five-hour limit reported for this Ultra login
  weekly         █████░░░░░   54.0% used  reset 08:00 (in 1d 20h)
  weekly (Fable) █░░░░░░░░░   12.0% used  reset 08:00 (in 1d 20h)
                 a limit inside the weekly allowance, not in addition to it
  spend          ████░░░░░░   41.3% used  $41.28 of $100.00 budget (informational, not enforced)
                 limit   unknown
                 period  2026-12-01 to 2027-01-01 (calendar month, UTC)
                 source  Console cost analytics for the configured user id, delayed data as of 10:00 (2h 0m ago)
  plan           Ultra
```

A shared seat whose login reports usage credits with a limit, and no
windows:

<!-- example: human-seat -->
```text
NOKORI METER

Claude
  5h             unknown: not reported
  weekly         unknown: not reported
  weekly (Fable) unknown: not reported
  spend          [----------]    2.5% used  $12.34 of $500.00 limit
                 limit   enforced (for this login)
                 period  not reported by this source
                 source  Claude Code login, live data as of 12:00 (0s ago)
                 scope   usage credits reported for this login; personal scope not verified
```

Codex reporting a reached limit and no window data (here: a team
workspace member whose credits are used up):

<!-- example: human-codex-limit-reached -->
```text
NOKORI METER

Codex
  5h      unknown: limit reached: workspace out of credits (ask workspace owner to refill)
  weekly  unknown: limit reached: workspace out of credits (ask workspace owner to refill)
  plan    team
  limit   limit reached: workspace out of credits (ask workspace owner to refill)
```

Codex windows of a day and of a month keep their own names:

<!-- example: human-codex-daily-monthly -->
```text
NOKORI METER

Codex
  daily   █░░░░░░░░░   12.0% used  reset 00:00 (in 12h 0m)
  monthly ███░░░░░░░   34.0% used  reset 00:00 (in 14d 12h)
```

A failed provider shows its status, nokori's message and the reason code:
`  unavailable: codex is not installed or not on PATH [not_installed]`.

## Compact output (`--compact`)

One line per provider; the time left of the shortest window ends the line.
Unlimited quotas are left out, as in the default view and the status line.

<!-- example: compact -->
```text
codex    5h 27% · weekly 59%, in 4h 20m
copilot  premium_interactions 123/1000 (12% used)
claude   5h n/a · weekly 54% · weekly (Fable) 12% · spend $41.28/~$100.00 (41.3% of informational budget), in 1d 20h
```

<!-- example: compact-codex -->
```text
codex    5h limit reached · weekly limit reached
codex    daily 12% · monthly 34%, in 12h 0m
```

<!-- example: compact-failures -->
```text
codex    unavailable (codex is not installed or not on PATH)
copilot  auth_error (not logged in; run `gh auth login`)
claude   unavailable (no Claude source applies: log in to Claude Code with a subscription, or configure admin billing)
```

## Status line (`--statusline`)

One line of printable ASCII for status bars and scripts:

    line  = cell *( " | " cell )
    cell  = provider *( " " item )          ; provider answered
          / provider " " failure            ; provider failed
    item  = label ":" value
    value = 1*3DIGIT "%"                    ; used percentage
          / "n/a"                           ; not applicable
          / "-"                             ; unknown or unavailable
          / "!!"                            ; limit reached, no window data
          / money [ "/" money ]             ; spend and the provider's enforced limit
          / money "/~" money                ; spend and the informational budget
          / money "/unl"                    ; spend, provider reports no limit
    money = "$" 1*DIGIT "." 2DIGIT          ; USD; other currencies: amount then code, e.g. 41.28EUR
    failure = "auth" / "unavail" / "err"    ; auth_error, unavailable, error

Every cell names its provider and every value names its metric, so removing
a provider or a metric never changes the meaning of what remains. Unlimited
quotas are left out. The label `spend?` marks spend whose personal scope is
not verified.

<!-- example: statusline -->
```text
codex 5h:27% wk:59% | copilot premium:12% | claude 5h:n/a wk:54% fable:12% spend:$41.28/~$100.00
```

<!-- example: statusline-seat -->
```text
claude 5h:- wk:- fable:- spend?:$12.34/$500.00
```

A GitHub account without Copilot access answers, so Copilot is `ok`, but
its quota does not exist:

<!-- example: statusline-no-copilot-access -->
```text
copilot premium:n/a
```

Codex with a reached limit and no window data, then with a daily and a
monthly window:

<!-- example: statusline-codex -->
```text
codex 5h:!! wk:!! | codex day:12% mo:34%
```

<!-- example: statusline-failures -->
```text
codex unavail | copilot auth | claude unavail
```

## JSON (`--json`)

Top level: `schema_version` (the integer 2), `generated_at` and
`providers`, an object with one member per requested provider. Each provider
has every member below; members that do not apply are `null` or empty.

| Member | Content |
| --- | --- |
| `status` | `ok`, `auth_error`, `unavailable` or `error` |
| `reason` | `null`, or `{code, message}` when the status is not `ok` |
| `plan` | the plan label when known, else `null` |
| `sources` | one entry per source: `source`, `outcome` (`answered`, `failed`, `not_applicable`, `not_contactable`), `fetched_at` when answered, `reason` otherwise, `from_cache`, and `cache_age_seconds` when served from the cache |
| `windows` | reported windows: `metric`, `name`, `used_percent`, `remaining_percent`, `reset_at`, `duration_minutes`; Fable's window adds `"within": "claude.weekly"` |
| `quotas` | reported quotas: `metric`, `name`, `unit`, `unlimited`, `used`, `limit`, `remaining`, `used_percent`, `remaining_percent`, `reset_at`; counts and percentages are `null` when unlimited or not reported |
| `spend` | `null`, or the spend object below |
| `absent` | enabled metrics without a value: `metric`, `state`, `reason`, `message` |
| `limit_reached` | Codex: `null` or `{code, message}` |
| `credits` | Codex: `null` or `{state}` with `state` one of `unlimited`, `balance` (with `balance`, a decimal string), `none`, `unrecognized` |

The spend object: `metric`; `source`; `selected_by`; `scope`; `amount` and
`currency`; `period` (`null` when the source does not report one, else
`kind`, `start` inclusive, `end` exclusive); `limit` (`state`, and for
`enforced` also `amount`, `currency` and `origin`, for `unavailable` a
`reason`); `budget` (`null`, or `amount`, `currency`, `informational`,
always `true`, `compared`, and `not_compared_reason` when not compared);
`percent_used` and `percent_basis` (`null` when there is no basis);
`data_as_of`; `freshness`; `notes`.

The percentage of a spend is taken against the provider's enforced limit
when one above zero exists in the spend's currency; an enforced limit of
zero has no percentage. Otherwise a configured `monthly_budget_usd` is the
basis, but only when the period is a UTC calendar month and the currency is
USD. The budget is informational: nokori never enforces it and it never
replaces or hides an enforced limit.

<!-- example: json -->
```json
{
  "schema_version": 2,
  "generated_at": "2026-12-17T12:00:00Z",
  "providers": {
    "codex": {
      "status": "ok",
      "reason": null,
      "plan": "plus",
      "sources": [
        {
          "source": "codex_app_server",
          "outcome": "answered",
          "fetched_at": "2026-12-17T12:00:00Z",
          "from_cache": false
        }
      ],
      "windows": [
        {
          "metric": "codex.five_hour",
          "name": "5h",
          "used_percent": 27,
          "remaining_percent": 73,
          "reset_at": "2026-12-17T16:20:00Z",
          "duration_minutes": 300
        },
        {
          "metric": "codex.weekly",
          "name": "weekly",
          "used_percent": 59,
          "remaining_percent": 41,
          "reset_at": "2026-12-20T12:00:00Z",
          "duration_minutes": 10080
        }
      ],
      "quotas": [],
      "spend": null,
      "absent": [],
      "limit_reached": null,
      "credits": null
    },
    "copilot": {
      "status": "ok",
      "reason": null,
      "plan": "business",
      "sources": [
        {
          "source": "copilot_user",
          "outcome": "answered",
          "fetched_at": "2026-12-17T12:00:00Z",
          "from_cache": false
        }
      ],
      "windows": [],
      "quotas": [
        {
          "metric": "copilot.premium_requests",
          "name": "premium_interactions",
          "unit": "premium_requests",
          "unlimited": false,
          "used": 123,
          "limit": 1000,
          "remaining": 877,
          "used_percent": 12.3,
          "remaining_percent": 87.7,
          "reset_at": "2027-01-01T00:00:00Z"
        },
        {
          "metric": "copilot.other_quotas.chat",
          "name": "chat",
          "unit": "ai_credits",
          "unlimited": true,
          "used": null,
          "limit": null,
          "remaining": null,
          "used_percent": null,
          "remaining_percent": null,
          "reset_at": null
        }
      ],
      "spend": null,
      "absent": [],
      "limit_reached": null,
      "credits": null
    },
    "claude": {
      "status": "ok",
      "reason": null,
      "plan": "Ultra",
      "sources": [
        {
          "source": "claude_session",
          "outcome": "answered",
          "fetched_at": "2026-12-17T12:00:00Z",
          "from_cache": false
        },
        {
          "source": "console_cost_analytics",
          "outcome": "answered",
          "fetched_at": "2026-12-17T12:00:00Z",
          "from_cache": false
        }
      ],
      "windows": [
        {
          "metric": "claude.weekly",
          "name": "weekly",
          "used_percent": 54,
          "remaining_percent": 46,
          "reset_at": "2026-12-19T08:00:00Z",
          "duration_minutes": 10080
        },
        {
          "metric": "claude.fable_weekly",
          "name": "weekly (Fable)",
          "used_percent": 12,
          "remaining_percent": 88,
          "reset_at": "2026-12-19T08:00:00Z",
          "duration_minutes": 10080,
          "within": "claude.weekly"
        }
      ],
      "quotas": [],
      "spend": {
        "metric": "claude.spend",
        "source": "console_cost_analytics",
        "selected_by": "configured_user_id",
        "scope": "personal",
        "amount": "41.28",
        "currency": "USD",
        "period": {
          "kind": "calendar_month_utc",
          "start": "2026-12-01T00:00:00Z",
          "end": "2027-01-01T00:00:00Z"
        },
        "limit": {
          "state": "unknown"
        },
        "budget": {
          "amount": "100.00",
          "currency": "USD",
          "informational": true,
          "compared": true
        },
        "percent_used": 41.28,
        "percent_basis": "informational_budget",
        "data_as_of": "2026-12-17T10:00:00Z",
        "freshness": "delayed",
        "notes": []
      },
      "absent": [
        {
          "metric": "claude.five_hour",
          "state": "not_applicable",
          "reason": "no_five_hour_limit",
          "message": "not applicable: no five-hour limit reported for this Ultra login"
        }
      ],
      "limit_reached": null,
      "credits": null
    }
  }
}
```

A failed provider:

<!-- example: json-failure -->
```json
{
  "schema_version": 2,
  "generated_at": "2026-12-17T12:00:00Z",
  "providers": {
    "codex": {
      "status": "unavailable",
      "reason": {
        "code": "not_installed",
        "message": "codex is not installed or not on PATH"
      },
      "plan": null,
      "sources": [
        {
          "source": "codex_app_server",
          "outcome": "failed",
          "reason": "not_installed",
          "from_cache": false
        }
      ],
      "windows": [],
      "quotas": [],
      "spend": null,
      "absent": [
        {
          "metric": "codex.five_hour",
          "state": "unavailable",
          "reason": "not_installed",
          "message": "unavailable: codex is not installed or not on PATH"
        },
        {
          "metric": "codex.weekly",
          "state": "unavailable",
          "reason": "not_installed",
          "message": "unavailable: codex is not installed or not on PATH"
        }
      ],
      "limit_reached": null,
      "credits": null
    }
  }
}
```

## Debug lines (`--debug`)

On stderr, before the output: per provider its status, reason code and the
number of payload entries it ignored (unrecognized kinds), and per source
its outcome, cache use and time taken. Only codes and numbers appear.

<!-- example: debug -->
```text
[debug] codex: status=ok reason=- ignored_entries=0
[debug] codex: source=codex_app_server outcome=answered cache=miss elapsed_ms=412
[debug] claude: status=ok reason=- ignored_entries=2
[debug] claude: source=claude_session outcome=answered cache=hit(age_s=21) elapsed_ms=-
[debug] claude: source=console_cost_analytics outcome=failed:rate_limited cache=miss elapsed_ms=230
```

## Exit status and usage errors

| Status | When |
| --- | --- |
| 0 | at least one requested provider is `ok`; also `--help` and `--version` |
| 1 | no requested provider is `ok`, or an unexpected internal error (`nokori: internal error`) |
| 2 | usage error: invalid arguments; an unreadable, malformed or invalid configuration file; `--provider` naming a disabled provider; a configuration that enables no provider; an enabled provider with every metric switched off |

An interrupt (Ctrl-C) ends `nokori` by the signal, without a message.

On a usage error nothing is written to stdout and no provider is contacted.
Each problem is one line on stderr naming the file (with the home directory
shown as `~`), the line and column when known, the key path and what is
expected. A configured value is never repeated, and an argument is quoted
only when it is a short plain option or provider name.

<!-- example: usage-error -->
```text
nokori: ~/.config/nokori-meter/config.toml:2:8: providers.claude.mode: expected one of "auto", "subscription", "enterprise", "console"
nokori: ~/.config/nokori-meter/config.toml:5:22: providers.claude.billing.monthly_budget_usd: expected a decimal string greater than zero with at most two decimals, such as "100.00"
```

`--help` and `--version` never read the configuration. `--help` (or `-h`)
anywhere wins over everything, then `--version`; `--json` wins over
`--statusline`, which wins over human output; `--compact` only changes human
output.

## Codes

### Failure reasons

These appear as `reason.code` of a failed provider, as the `reason` of an
`unavailable` metric and of a failed source, and in `--debug` lines.

| Code | Meaning |
| --- | --- |
| `not_installed` | the vendor's command-line tool is not installed or not on PATH |
| `start_failed` | the vendor's command-line tool was found but could not be started |
| `not_logged_in` | not logged in with the vendor's tool |
| `auth_rejected` | the vendor rejected the stored login (for example HTTP 401 or 403) |
| `credential_expired` | the stored Claude Code login has expired; open Claude Code to renew it (nokori never refreshes it) |
| `credential_unavailable` | the stored login could not be read (for example a locked or refused macOS Keychain, or `CLAUDE_CONFIG_DIR` or `CLAUDE_SECURESTORAGE_CONFIG_DIR` set but empty, so that no Keychain item can be named) |
| `identity_unknown` | cannot determine the active Claude Code identity |
| `timeout` | no answer before the deadline |
| `protocol_error` | unexpected answer from the vendor (malformed, oversized line, early exit, unexpected shape) |
| `rpc_error` | the vendor's tool reported an error |
| `exit_status` | the vendor's tool failed with an exit status (the number is in the message) |
| `http_status` | unexpected HTTP status (the number is in the message) |
| `rate_limited` | HTTP 429; the source is not asked again before the cache period has passed |
| `server_error` | HTTP 5xx |
| `network_error` | the connection failed, including TLS verification (proxies from the environment are not used) |
| `tls_trust_unavailable` | no trusted TLS certificates were found (`SSL_CERT_FILE`, then `NOKORI_CA_BUNDLE`, then the system bundle; a set variable without certificates fails closed) |
| `response_too_large` | the answer exceeded the size limit |
| `attribution_mismatch` | billing data was not attributed to exactly the configured user |
| `billing_user_id_missing` | admin billing needs `providers.claude.billing.user_id` |
| `billing_key_not_configured` | admin billing needs `providers.claude.billing.admin_key_env` |
| `billing_key_unset` | the environment variable named by `admin_key_env` is not set (the message names the variable) |
| `billing_kind_undecidable` | the key is neither an Enterprise nor a Console key; set `providers.claude.mode` |
| `admin_key_rejected` | Anthropic rejected the admin key, or it lacks the read scope (`read:spend_limits` for Enterprise spend limits; a Console Admin key or `read:analytics` for cost) |
| `spend_limits_not_supported` | the organization answered that it has no Enterprise spend limits (for example a Console organization); set `mode = "console"` |
| `no_source` | no Claude source applies: neither a subscription login nor configured admin billing |
| `internal_error` | an unexpected internal failure |

### Absence reasons

| State | Code | Meaning |
| --- | --- | --- |
| `not_applicable` | `no_five_hour_limit` | no five-hour limit reported for this Ultra login |
| `not_applicable` | `not_subscription_login` | the active Claude Code login is not a subscription login |
| `not_applicable` | `usage_credits_disabled` | usage credits are not enabled for this login |
| `not_applicable` | `no_copilot_access` | this GitHub account has no Copilot access |
| `unknown` | `not_reported` | the source answered without this metric |
| `unknown` | `limit_reached` | Codex reports a reached limit and no window data (status line `!!`) |
| `unknown` | `no_data_for_period` | billing data does not cover the current period yet |
| `unknown` | `unsupported_currency` | the spend is reported in a currency outside nokori's table (USD, EUR, GBP, CAD, AUD, NZD, CHF, SEK, NOK, DKK, SGD, HKD, CNY, INR with two decimals; JPY and KRW with none) |
| `unavailable` | a failure reason | see above |

### Codex limit states (`limit_reached.code`)

`rate_limit_reached`, `workspace_owner_credits_depleted`,
`workspace_member_credits_depleted`, `workspace_owner_usage_limit_reached`,
`workspace_member_usage_limit_reached`, and `unrecognized` for a value
nokori does not know.

### Spend

| Member | Values |
| --- | --- |
| `source` | `member_session` (the login's own usage credits), `enterprise_spend_limits`, `console_cost_analytics` |
| `selected_by` | `active_login`, `configured_user_id` |
| `scope` | `personal`; `unverified` when the login's usage credits cannot be shown to be personal (shared seats) |
| `limit.state` | `enforced`, `unlimited`, `not_applicable`, `unknown`, `unavailable` |
| `limit.origin` | `login`, `user`, `seat_tier`, `group`, `organization`, `unrecognized` |
| `freshness` | `live`, `delayed` (analytics that the provider refreshes with a delay) |
| `notes` | `zero_may_be_unavailable`: the provider may report zero while the reading is temporarily unavailable; `limit_auto_raised`: the limit was raised automatically and will be reverted later |
| `percent_basis` | `enforced_limit`, `informational_budget` |
| `budget.not_compared_reason` | `enforced_limit`, `period_not_calendar_month`, `currency_not_usd` |

### Sources

`codex_app_server`, `copilot_user`, `claude_session`,
`enterprise_spend_limits`, `console_cost_analytics`, and `admin_billing` for
admin billing whose kind could not be decided.
