# readest

`settings.json` is stowed as a symlink; Readest writes through it, so
the repo copy updates live.

Readest saves it as one minified line. A git clean filter pretty-prints
it on staging and drops volatile runtime state (top-level
`lastOpenBooks` and `lastSyncedAt*`), so they never show as changes.
Filter config isn't versioned, so after a fresh clone run:

```sh
git config filter.readest-settings.clean \
  'jq --indent 2 '\''del(.lastOpenBooks) | with_entries(select(.key | startswith("lastSyncedAt") | not))'\'''
```

Without it, `git add` stores the minified line with the volatile keys,
and diffs become unreadable.

A checkout writes the file without those keys; Readest falls back to
defaults (one full re-sync). Nested `<service>.lastSyncedAt` keys are
kept, since those integrations are disabled and don't churn.
