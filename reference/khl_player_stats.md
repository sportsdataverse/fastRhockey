# **KHL Player Stats**

League player stats of a tournament, one page (one row per player);
goalies come as one list of every page, sorted by games played.

## Usage

``` r
khl_player_stats(
  season = NULL,
  stage = "regular",
  position = NULL,
  club = NULL,
  page = 1,
  headers = NULL,
  tournament_id = NULL,
  per_page = 20,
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

- position:

  Position group: goalies, defenses, forwards, skaters or all. NULL =
  the site's default. One of `goalies`, `defenses`, `forwards`,
  `skaters`, `all`.

- club:

  Club slug (khl_stat_filters, filter clubs_full) or all. NULL = every
  club.

- page:

  1-based page. Loop until a page comes back shorter than per_page.
  Ignored for `position = "goalies"` (every page is fetched).

- headers:

  Named list of extra request headers, merged over the defaults
  (`X-Requested-With`, `Origin`, `Referer`). The cookie jar and `sessid`
  are kept in-process, so nothing needs reusing across calls.

- tournament_id:

  khl.ru tournament id (tnId), sent as is instead of season / stage
  (1369 = 2025-26 regular season, 1370 its playoff; the schedule's
  tournament_id column). The All-Star games have their own.

- per_page:

  Rows per page: 12, 20, 24 or 36. Keep 20: the site computes page
  counts and ranks for 20.

- return_parsed:

  Logical. `TRUE` (default) returns the parsed `fastRhockey_data`
  tibble; `FALSE` returns the raw khl.ru envelope as a list (`status`,
  `data`, `errors`; betting fields removed).

## Value

A `fastRhockey_data` tibble (45 columns; zero rows with the same columns
when the payload is empty), or the raw body as a list when
`return_parsed = FALSE`. Raises `fastRhockey_no_data` (nothing there, or
an unknown season / stage), `fastRhockey_asset_fetch` (an error
envelope, an answer for another id than the one asked, or a failed
fetch) and `fastRhockey_bad_request` (an invalid argument or an HTTP 400
/ 422).

|  |  |  |
|----|----|----|
| col_name | types | description |
| group | character | List the row comes from (position group / roster section) |
| rank | integer | 1-based position in its table / list |
| player_id | integer | khl.ru player id; equals webcaster player khl_id |
| player_name | character | Player name as the site prints it (Russian on www.khl.ru) |
| image | character | Player photo URL on khl.ru (team-season specific) |
| jn | integer | Jersey number (not an id; 0 on a team event) |
| gp | integer | Games played by the player |
| g | integer | Goals scored by the player |
| a | integer | Assists credited to the player |
| pts | integer | Points (goals plus assists) |
| pm | integer | Plus-minus rating of the player |
| plus | integer | Plus (on ice for a goal for) |
| minus | integer | Minus (on ice for a goal against) |
| pim | integer | Penalty minutes |
| eqg | integer | Even-strength goals |
| ppg | integer | Power-play goals |
| shg | integer | Short-handed goals |
| otg | integer | Overtime goals scored by the player |
| gwg | integer | Game-winning goals |
| sds | integer | Shootout-deciding goals |
| sog | integer | Shots on goal by the player |
| sog_pct | numeric | Shooting percentage |
| sog_avg | numeric | Shots on goal per game |
| fo | integer | Faceoffs taken by the player |
| fow | integer | Faceoffs won by the player |
| fo_pct | numeric | Faceoff win percentage |
| toi_avg | character | Average time on ice per game (mm:ss) |
| sft_avg | numeric | Average shifts per game |
| tie_avg | character | Average even-strength time on ice per game |
| sfte_avg | numeric | Average even-strength shifts per game |
| tipp_avg | character | Average power-play time on ice per game |
| sftpp_avg | numeric | Average power-play shifts per game |
| tish_avg | character | Average short-handed time on ice per game |
| sftsh_avg | numeric | Average short-handed shifts per game |
| hits | integer | Hits (body checks) |
| bls | integer | Shots blocked by the player |
| w | integer | Wins (goalies only) |
| l | integer | Losses (goalies only) |
| sop | integer | Games that went to a shootout (goalies only) |
| ga | integer | Goals against (goalies only) |
| sv | integer | Saves, shots on goal stopped (goalies only) |
| sv_pct | numeric | Save percentage on a 0-100 scale, e.g. 92.2 (goalies only) |
| gaa | numeric | Goals-against average, 60 min x goals against / time on ice (goalies only) |
| so | integer | Shutouts, games without a goal against (goalies only) |
| toi | character | Total time on the ice, mm:ss, e.g. "3521:21" (goalies only; NA when none) |

## Details

Endpoint: `POST https://www.khl.ru/rest/stat/players/`.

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

**Goalies.** `position = "goalies"` fetches every page (the page count
is the first page's `nav.max`) and returns them as one list sorted by
games played, then wins (both descending), then name and player link:
khl.ru orders goalies by goals-against average ascending and ignores
sort fields, so its page 1 is the goalies without a game. `page` is
ignored. A partial list (a missing page, a row count that does not fit
the page count, a player on two pages, more than 30 pages) raises
`fastRhockey_asset_fetch`. Skaters are one page, as asked.

Check the provider's terms of use before redistributing this data.

## See also

[family_khl](https://fastRhockey.sportsdataverse.org/reference/family_khl.md)
lists every function in this family.

## Examples

``` r
# \donttest{
  try(khl_player_stats(position = "forwards", season = 2026))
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
