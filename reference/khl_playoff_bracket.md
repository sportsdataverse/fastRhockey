# **KHL Playoff Bracket**

Playoff bracket: one row per team per series.

## Usage

``` r
khl_playoff_bracket(
  season = NULL,
  headers = NULL,
  tournament_id = NULL,
  return_parsed = TRUE
)
```

## Arguments

- season:

  Season by its END year (2026 = 2025-26), mapped to the KHL tournament
  id (tnId) through the webcaster season table (khl_webcaster_stages).
  Required unless tournament_id is given.

- headers:

  Named list of extra request headers, merged over the defaults
  (`X-Requested-With`, `Origin`, `Referer`). The cookie jar and `sessid`
  are kept in-process, so nothing needs reusing across calls.

- tournament_id:

  khl.ru tournament id (tnId), sent as is instead of season / stage
  (1369 = 2025-26 regular season, 1370 its playoff; the schedule's
  tournament_id column). The All-Star games have their own.

- return_parsed:

  Logical. `TRUE` (default) returns the parsed `fastRhockey_data`
  tibble; `FALSE` returns the raw khl.ru envelope as a list (`status`,
  `data`, `errors`; betting fields removed).

## Value

A `fastRhockey_data` tibble (9 columns; zero rows with the same columns
when the payload is empty), or the raw body as a list when
`return_parsed = FALSE`. Raises `fastRhockey_no_data` (nothing there, or
an unknown season / stage), `fastRhockey_asset_fetch` (an error
envelope, an answer for another id than the one asked, or a failed
fetch) and `fastRhockey_bad_request` (an invalid argument or an HTTP 400
/ 422).

|  |  |  |
|----|----|----|
| col_name | types | description |
| round | integer | Playoff round number |
| wins_to_advance | integer | Wins needed to win a series of the round |
| pair | integer | Series number within the round |
| conference | character | Conference (west / east) |
| seed | integer | Conference seed |
| club_id | integer | khl.ru CLUB id (stable across seasons; joins webcaster team khl_id) |
| name | character | Name in Russian (Cyrillic); the \*\_en / \*en sibling holds the English transliteration |
| series_wins | integer | Wins in the series so far |
| game_ids | character | khl.ru game ids of the series, comma-joined |

## Details

Endpoint: `POST https://www.khl.ru/rest/standings/playoff/`.

khl.ru REST needs a primed session (a GET of the site root sets the
cookie jar and the Bitrix `sessid`, then each call POSTs a form); this
is done for you, one session per host per R session, re-primed when the
site rotates its cookie or the `sessid` expires. No route takes a year:
`season` (the END year, 2026 = 2025/26) and `stage` are mapped to the
tournament id (tnId) through the webcaster season table, or pass
`tournament_id` (the All-Star games have their own tnId).

Ids and counts are integers; a column holding values past 2^31 (epoch
milliseconds) is returned as a whole-number double.

At least one second is left between two requests to a host.

Check the provider's terms of use before redistributing this data.

## See also

[family_khl](https://fastRhockey.sportsdataverse.org/reference/family_khl.md)
lists every function in this family.

## Examples

``` r
# \donttest{
  try(khl_playoff_bracket(season = 2026))
#> Error in .polite_perform(req) : 
#>   khl.api.webcaster.pro/api/khl_mobile/data.json: fetch failed after 3
#> attempts: Failed to perform HTTP request. Caused by error in
#> `curl::curl_fetch_memory()`: ! Could not resolve hostname
#> [khl.api.webcaster.pro]: Could not resolve host: khl.api.webcaster.pro
#> Caused by error in `httr2::req_perform()` at fastRhockey/R/euro_hockey_runtime.R:85:5:
#> ! Failed to perform HTTP request.
#> Caused by error in `curl::curl_fetch_memory()`:
#> ! Could not resolve hostname [khl.api.webcaster.pro]:
#> Could not resolve host: khl.api.webcaster.pro
# }
```
