# Curated release notes

Optional highlight-style notes, one file per version (`X.Y.Z.md`).

`site-release.yml` uses a file here when it is passed via the `notes_file`
dispatch input:

```bash
gh workflow run site-release.yml -f version=1.6.0 \
  -f notes_file=.github/release-notes/1.6.0.md
```

Without one, the workflow auto-generates notes from the PRs merged since
the previous release tag (grouped by content / CI / other, with links) —
see `.github/scripts/build-release-notes.py`.

`1.5.0.md` is kept as the worked example of the shape: an intro line
naming the theme of the release, `## Highlights` with themed subsections,
`## Release Validation` citing the actual workflow runs, `## Links`.
Write for a reader who has not followed the issue tracker; one line per
user-visible outcome, with the PR number in parentheses.
