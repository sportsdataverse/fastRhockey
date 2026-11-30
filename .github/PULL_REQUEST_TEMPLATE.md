## Summary

<!-- 2-3 sentences: what does this PR do at a high level? -->

## Type of Change

- [ ] Bug fix (non-breaking change that fixes an issue)
- [ ] New feature (non-breaking change that adds functionality)
- [ ] Breaking change (fix or feature that would cause existing functionality to change)
- [ ] Documentation update
- [ ] Deprecation (marking functions for future removal)
- [ ] CI/build (workflow, package config, or infrastructure changes)

## Changes Made

<!--
List every change. Example rows:
| `R/pwhl_standings.R` | `pwhl_standings()` resolves `season` to the HockeyTech season id | it always returned 2023-24 |
| `tests/testthat/test-pwhl_standings.R` | offline test on a captured standings body | regression guard |
| `man/`, `NAMESPACE` | regenerated with `devtools::document()` | roxygen changes |
-->

| File | Change | Why |
|------|--------|-----|
| | | |

## Rationale & Decision Log

<!-- WHY changes were made; alternatives considered; trade-offs -->

## Testing & Validation

- [ ] `devtools::check()` passes with no ERRORs or WARNINGs
- [ ] `devtools::test()` -- all existing tests pass (live tests always skip on CRAN and CI; run the affected family locally with its `RUN_*_TESTS=1` toggle)
- [ ] New tests added for new/changed functions
- [ ] Tested on at least one platform (macOS / Windows / Linux)

### Validation Evidence

<!-- Screenshots, test output, or example results -->

## Documentation

- [ ] roxygen2 docs updated (`devtools::document()`)
- [ ] `NEWS.md` updated with user-facing changes
- [ ] Vignettes updated (if applicable)
- [ ] pkgdown site builds (`pkgdown::build_site()`)

## Checklist

- [ ] Branch follows naming convention: `<type>/<short-description>`
- [ ] Commit messages follow [Conventional Commits](https://www.conventionalcommits.org/) (`<type>(<scope>): <description>`)
- [ ] No debug code, print statements, or TODO comments without context
- [ ] Wrapper `tryCatch` bodies are wrapped in `.fastRhockey_with_warnings("<fn>", { ... })` with no `warning =` handler, and every `error =` handler names the cause (`{conditionMessage(e)}`)
- [ ] A wrapper built on another wrapper calls it through `.fastRhockey_lookup()`; a helper that parses the body itself calls `check_status()` or `.fastRhockey_stop_for_http_status()` first; an ESPN helper that pastes an id into a URL calls `.espn_check_id()` before the request
- [ ] NAMESPACE regenerated if imports/exports changed
- [ ] DESCRIPTION version bumped (if releasing)

> **Reminder:** Run `devtools::check()` and `devtools::test()` before requesting review.
> Use Conventional Commits: `feat(nhl):`, `fix(pwhl):`, `docs(pkgdown):`, `test(nhl):`, etc.

## Rollback Plan

<!-- Specific steps to revert if needed -->
