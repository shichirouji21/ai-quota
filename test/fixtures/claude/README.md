# Claude fixtures

All values are synthetic. Identifiers, names and addresses carry the word
CANARY so that a test can prove none of them reaches any output.

- `oauth_usage_individual.json`, `oauth_usage_team.json`: the previous
  program's fixtures (September 2026), kept unchanged.
- `oauth_usage_ultra.json`: the shape of a 200 answer of
  `GET /api/oauth/usage` for an Ultra login, values invented.
- `spend_limits_monthly.json`, `spend_limits_periods.json`: shaped on the
  request and response examples of the Spend Limits API page and the
  "List Effective Spend Limits" API reference
  (platform.claude.com/docs/en/manage-claude/spend-limits-api and
  /docs/en/api/beta/organization/spend_limits/effective/list), read
  2026-12-18.
- `analytics_cost_month.json`: shaped on the "Get Cost By Dimension" API
  reference and the Usage and Cost Analytics API page
  (platform.claude.com/docs/en/api/beta/organization/analytics/cost/list
  and /docs/en/manage-claude/usage-cost-analytics-api), read 2026-12-18.
