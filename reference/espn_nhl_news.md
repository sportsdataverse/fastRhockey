# **Get ESPN NHL News**

**Get ESPN NHL News**

## Usage

``` r
espn_nhl_news(limit = 50, ...)
```

## Arguments

- limit:

  Maximum number of articles to return (default `50`).

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per article:

|               |           |                                         |
|---------------|-----------|-----------------------------------------|
| col_name      | types     | description                             |
| article_id    | character | ESPN article identifier.                |
| now_id        | character | ESPN Now identifier.                    |
| content_key   | character | Content management key.                 |
| type          | character | Article type (e.g. "Story", "Media").   |
| headline      | character | Article headline.                       |
| description   | character | Article description/excerpt.            |
| last_modified | character | ISO 8601 last-modified datetime.        |
| published     | character | ISO 8601 published datetime.            |
| byline        | character | Author byline.                          |
| premium       | logical   | Whether the article is premium content. |
| image_href    | character | URL of the lead image.                  |
| web_href      | character | URL of the article on ESPN.com.         |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_news(limit = 10))
#> ── NHL News data from ESPN.com ──────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 17:26:54 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50886371   1-50886371 50886371-1-6-1 Story NHL Ton… Find game … 2026-12-27T1…
#>  2 50890102   1-50890102 50890102-1-22… Prev… Sharks … San Jose S… 2026-12-27T0…
#>  3 50890101   1-50890101 50890101-1-22… Prev… Wild ta… Vegas Gold… 2026-12-27T0…
#>  4 50890100   1-50890100 50890100-1-22… Prev… Buffalo… Detroit Re… 2026-12-27T0…
#>  5 50890099   1-50890099 50890099-1-22… Prev… Boston … Boston Bru… 2026-12-27T0…
#>  6 50890098   1-50890098 50890098-1-22… Prev… Edmonto… Edmonton O… 2026-12-27T0…
#>  7 50890097   1-50890097 50890097-1-22… Prev… Tampa B… Tampa Bay … 2026-12-27T0…
#>  8 50890096   1-50890096 50890096-1-22… Prev… Canadie… Dallas Sta… 2026-12-27T0…
#>  9 50890095   1-50890095 50890095-1-22… Prev… Predato… Nashville … 2026-12-27T0…
#> 10 50890094   1-50890094 50890094-1-22… Prev… Kings v… Los Angele… 2026-12-27T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
