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
#> ℹ Data updated: 2026-12-31 16:28:11 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50922545   1-50922545 50922545-1-6-1 Story Wysh Li… Arizona ne… 2026-12-31T1…
#>  2 50921215   1-50921215 50921215-1-6-1 Story NHL Ton… Find game … 2026-12-31T1…
#>  3 50502384   1-50502384 50502384-1-6-1 Story The Con… Follow alo… 2026-12-31T1…
#>  4 50927981   1-50927981 50927981-1-22… Prev… Nashvil… Florida Pa… 2026-12-31T0…
#>  5 50927980   1-50927980 50927980-1-22… Prev… Flyers … Philadelph… 2026-12-31T0…
#>  6 50927979   1-50927979 50927979-1-22… Prev… Chicago… Boston Bru… 2026-12-31T0…
#>  7 50927978   1-50927978 50927978-1-22… Prev… New Jer… New Jersey… 2026-12-31T0…
#>  8 50927977   1-50927977 50927977-1-22… Prev… Capital… Washington… 2026-12-31T0…
#>  9 48431082   1-48431082 48431082-1-6-1 Story Which N… Scotty Bow… 2026-12-31T0…
#> 10 50927385   1-50927385 50927385-1-29… Media Toronto… Toronto Ma… 2026-12-31T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
