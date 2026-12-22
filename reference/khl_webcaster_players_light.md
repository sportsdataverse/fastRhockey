# **KHL Webcaster Players (Light)**

Every current player: webcaster id, khl.ru id, jersey and team (one row
per player).

## Usage

``` r
khl_webcaster_players_light(locale = "en", return_parsed = TRUE)
```

## Arguments

- locale:

  Response language: en or ru. One of `en`, `ru`.

- return_parsed:

  Logical. `TRUE` (default) returns the parsed `fastRhockey_data`
  tibble; `FALSE` returns the raw JSON body as a list (betting fields
  and the caller's IP removed).

## Value

A `fastRhockey_data` tibble (10 columns; zero rows with the same columns
when the payload is empty), or the raw body as a list when
`return_parsed = FALSE`. Raises `fastRhockey_no_data` (nothing there, or
an unknown season / stage), `fastRhockey_asset_fetch` (an error
envelope, an answer for another id than the one asked, or a failed
fetch) and `fastRhockey_bad_request` (an invalid argument or an HTTP 400
/ 422).

|  |  |  |
|----|----|----|
| col_name | types | description |
| id | integer | Webcaster id of the `row` object (webcaster key space); join to khl.ru through its khl_id |
| shirt_number | integer | Jersey number (not an id) |
| khl_id | integer | khl.ru id of the `row` object (site key space): the join key to khl-rest |
| image | character | Player photo URL on khl.ru |
| name | character | Name (English with locale=en) |
| team_id | integer | Webcaster id of the `team` object (webcaster key space); join to khl.ru through its khl_id |
| team_khl_id | integer | khl.ru club id of the `team` object (site key space): the join key to khl-rest |
| team_name | character | Team name as the site prints it |
| team_location | character | Team city / region (English with locale=en) |
| team | character | Team (webcaster) |

## Details

Endpoint:
`GET https://khl.api.webcaster.pro/api/khl_mobile/players_v2_light.json`.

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
  try(khl_webcaster_players_light())
#> Error in .polite_perform(req) : 
#>   khl.api.webcaster.pro/api/khl_mobile/players_v2_light.json: fetch failed
#> after 3 attempts: Failed to perform HTTP request. Caused by error in
#> `curl::curl_fetch_memory()`: ! Could not resolve hostname
#> [khl.api.webcaster.pro]: Could not resolve host: khl.api.webcaster.pro
#> Caused by error in `httr2::req_perform()` at fastRhockey/R/euro_hockey_runtime.R:85:5:
#> ! Failed to perform HTTP request.
#> Caused by error in `curl::curl_fetch_memory()`:
#> ! Could not resolve hostname [khl.api.webcaster.pro]:
#> Could not resolve host: khl.api.webcaster.pro
# }
```
