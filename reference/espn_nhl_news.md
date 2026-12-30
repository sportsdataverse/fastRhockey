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
#> ℹ Data updated: 2026-12-30 23:01:33 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50922850   1-50922850 50922850-1-5-1 Head… Lightni… "The Light… 2026-12-30T2…
#>  2 50910878   1-50910878 50910878-1-6-1 Story NHL Ton… "Find game… 2026-12-30T1…
#>  3 50918538   1-50918538 50918538-1-22… Prev… Seattle… "Seattle K… 2026-12-30T0…
#>  4 50918537   1-50918537 50918537-1-22… Prev… Hurrica… "Carolina … 2026-12-30T0…
#>  5 50918536   1-50918536 50918536-1-22… Prev… Utah ho… "Colorado … 2026-12-30T0…
#>  6 50918535   1-50918535 50918535-1-22… Prev… Penguin… "Pittsburg… 2026-12-30T0…
#>  7 50918534   1-50918534 50918534-1-22… Prev… Flames … "Winnipeg … 2026-12-30T0…
#>  8 50918533   1-50918533 50918533-1-22… Prev… Rangers… "New York … 2026-12-30T0…
#>  9 50918532   1-50918532 50918532-1-22… Prev… Lightni… "Montreal … 2026-12-30T0…
#> 10 50918531   1-50918531 50918531-1-22… Prev… Los Ang… "Toronto M… 2026-12-30T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
