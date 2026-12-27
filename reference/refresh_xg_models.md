# Force re-download of xG models

Clears the cached xG model files, downloads them again from the
sportsdataverse-data `nhl_xg_models` release and reloads them. The
models normally load on first use and a stale cached copy is replaced
automatically, so this is only needed to repair a cache by hand. If the
download fails, the previous cache is restored. The second model
([`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md))
is refreshed too where it has been used, with a warning if its cached
copy had to be kept.

## Usage

``` r
refresh_xg_models()
```

## Value

Invisible NULL. Models are reloaded into the package namespace.

## Examples

``` r
if (FALSE) { # \dontrun{
  refresh_xg_models()
} # }
```
