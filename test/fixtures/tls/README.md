# Test certificates

Test-only material for the HTTPS seam tests, generated once with
`openssl` (EC P-256, valid until 2126). Nothing outside the test suite uses
or trusts these keys.

| File | What |
| --- | --- |
| `ca.pem` | the trusted test CA (its key was discarded) |
| `localhost.pem`, `localhost.key` | `localhost`, issued by the test CA |
| `untrusted.pem`, `untrusted.key` | `localhost`, issued by `other-ca.pem`, which is not trusted |
| `wrong-name.pem`, `wrong-name.key` | `other.example`, issued by the test CA |
| `other-ca.pem` | the untrusted CA (its key was discarded) |
