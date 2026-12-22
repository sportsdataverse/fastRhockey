# **KHL Webcaster Tables**

League table of every season (one row per season per team, from the
championship table).

## Usage

``` r
khl_webcaster_tables(locale = "en", return_parsed = TRUE)
```

## Arguments

- locale:

  Response language: en or ru. One of `en`, `ru`.

- return_parsed:

  Logical. `TRUE` (default) returns the parsed `fastRhockey_data`
  tibble; `FALSE` returns the raw JSON body as a list (betting fields
  and the caller's IP removed).

## Value

A `fastRhockey_data` tibble (29 columns; zero rows with the same columns
when the payload is empty), or the raw body as a list when
`return_parsed = FALSE`. Raises `fastRhockey_no_data` (nothing there, or
an unknown season / stage), `fastRhockey_asset_fetch` (an error
envelope, an answer for another id than the one asked, or a failed
fetch) and `fastRhockey_bad_request` (an invalid argument or an HTTP 400
/ 422).

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season END year (2026 = 2025-26) |
| season_label | character | Season label as sent (26/27, 2025/2026) |
| rank | integer | 1-based position in its table / list |
| gp | integer | Games played (gp = w + otw + sow + sol + otl + l) |
| w | integer | Regulation wins only: overtime (otw) and shootout (sow) wins are separate columns |
| otw | integer | Overtime wins (not counted in w) |
| sow | integer | Shootout wins (not counted in w) |
| sol | integer | Shootout losses |
| otl | integer | Overtime losses |
| otl_en | integer | Overtime losses with the net empty |
| l | integer | Regulation losses only: overtime (otl) and shootout (sol) losses are separate columns |
| pts | integer | Points: 2 per win of any kind, 1 per overtime or shootout loss (3-2-1 in early seasons such as 2013-14) |
| pts_pct | numeric | Points percentage |
| soa | integer | Shutouts against, 1-7 a season (the refs say shots on goal against; the values do not fit that; unverified) |
| so | integer | Shutouts (refs: khl-returns.md tables_v2) |
| gf | integer | Goals scored by the team |
| ga | integer | Goals allowed by the team |
| pim | integer | Penalty minutes |
| pima | integer | Opponents' penalty minutes |
| id | integer | Webcaster id of the `stages` object (webcaster key space); no khl.ru counterpart in the body |
| khl_id | integer | khl.ru club id of the `championship` object (site key space): the join key to khl-rest |
| image | character | Team logo URL (webcaster thumbnail) |
| tv_image | character | Team logo path on the KHL TV front end |
| name | character | Name (English with locale=en) |
| location | character | Team city / region (English with locale=en) |
| division | character | Division name (English with locale=en) |
| division_key | character | Division key (bobrov, tarasov, kharlamov, chernyshev) |
| conference | character | Conference (west / east) |
| conference_key | character | Conference key (east / west) |

## Details

Endpoint:
`GET https://khl.api.webcaster.pro/api/khl_mobile/tables_v2.json`.

The webcaster API is keyless JSON. Neither backend takes a year:
`season` (the END year, 2026 = 2025/26) and `stage` are mapped to the
webcaster stage id through the season table of
[`khl_webcaster_stages()`](https://fastRhockey.sportsdataverse.org/reference/khl_webcaster_stages.md)
(cached for the R session), or pass `stage_id`. Honours
`getOption("fastRhockey.proxy")`; betting fields and the caller's IP are
removed from every body.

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
  try(khl_webcaster_tables())
#> Error in .polite_perform(req) : 
#>   khl.api.webcaster.pro/api/khl_mobile/tables_v2.json: fetch failed after
#> 3 attempts: Failed to perform HTTP request. Caused by error in
#> `curl::curl_fetch_memory()`: ! Could not resolve hostname
#> [khl.api.webcaster.pro]: Could not resolve host: khl.api.webcaster.pro
#> Caused by error in `httr2::req_perform()` at fastRhockey/R/euro_hockey_runtime.R:85:5:
#> ! Failed to perform HTTP request.
#> Caused by error in `curl::curl_fetch_memory()`:
#> ! Could not resolve hostname [khl.api.webcaster.pro]:
#> Could not resolve host: khl.api.webcaster.pro
# }
```
