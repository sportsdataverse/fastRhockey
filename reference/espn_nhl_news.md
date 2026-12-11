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
#> ℹ Data updated: 2026-12-11 19:35:00 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50751445   1-50751445 50751445-1-5-1 Head… Connor … Connor McD… 2026-12-11T1…
#>  2 50742424   1-50742424 50742424-1-6-1 Story NHL Pow… The Hurric… 2026-12-11T1…
#>  3 50502384   1-50502384 50502384-1-6-1 Story The Con… Follow alo… 2026-12-11T1…
#>  4 50742928   1-50742928 50742928-1-6-1 Story NHL Ton… Find game … 2026-12-11T1…
#>  5 50750294   1-50750294 50750294-1-22… Prev… Blue Ja… Montreal C… 2026-12-11T0…
#>  6 50750293   1-50750293 50750293-1-22… Prev… Capital… Washington… 2026-12-11T0…
#>  7 50750292   1-50750292 50750292-1-22… Prev… Predato… Nashville … 2026-12-11T0…
#>  8 50750291   1-50750291 50750291-1-22… Prev… Lightni… Pittsburgh… 2026-12-11T0…
#>  9 50750290   1-50750290 50750290-1-22… Prev… Maple L… Vegas Gold… 2026-12-11T0…
#> 10 50750289   1-50750289 50750289-1-22… Prev… Flyers … Calgary Fl… 2026-12-11T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
