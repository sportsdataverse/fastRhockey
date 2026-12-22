# **KHL Schedule**

Season schedule and results of a tournament, one row per game (All-Star
games dropped).

## Usage

``` r
khl_schedule(
  season = NULL,
  stage = "regular",
  headers = NULL,
  tournament_id = NULL,
  return_parsed = TRUE
)
```

## Arguments

- season:

  Season by its END year (2026 = 2025-26), mapped to the KHL tournament
  id (tnId) through the webcaster season table (khl_webcaster_stages).
  NULL = the site's current season.

- stage:

  Which stage of the season: regular or playoff. One of `regular`,
  `playoff`.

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

A `fastRhockey_data` tibble (16 columns; zero rows with the same columns
when the payload is empty), or the raw body as a list when
`return_parsed = FALSE`. Raises `fastRhockey_no_data` (nothing there, or
an unknown season / stage), `fastRhockey_asset_fetch` (an error
envelope, an answer for another id than the one asked, or a failed
fetch) and `fastRhockey_bad_request` (an invalid argument or an HTTP 400
/ 422).

|  |  |  |
|----|----|----|
| col_name | types | description |
| game_id | integer | khl.ru game id; equals webcaster event khl_id / match_id |
| tournament_id | integer | khl.ru tournament (stage) id, tnId: 1369 = 2025-26 regular season, 1370 its playoff; equals webcaster stage khl_id |
| date | character | Game date YYYY-MM-DD (Moscow time) |
| time | character | Start time hh:mm (Moscow time); not a game clock |
| home_club_id | integer | Home CLUB id (stable across seasons; joins webcaster team khl_id) |
| home_name | character | Home team name (Russian on www.khl.ru) |
| away_club_id | integer | Visitor CLUB id (stable across seasons; joins webcaster team khl_id) |
| away_name | character | Visitor team name (Russian on www.khl.ru) |
| home_score | integer | Home goals (final, shootout winner counted) |
| away_score | integer | Visitor goals (final, shootout winner counted) |
| decision | character | OT or SO when decided in overtime / a shootout; null in regulation |
| period_scores | character | Per-period home:away scores, comma-joined |
| winner_club_id | integer | Club id of the winner |
| approved | integer | 1 = result confirmed by the league |
| arena_id | integer | khl.ru arena id |
| arena_name | character | Arena (city) name, from data.ARENAS |

## Details

Endpoint: `POST https://www.khl.ru/rest/calendar/list/`.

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
  try(khl_schedule(season = 2026))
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
