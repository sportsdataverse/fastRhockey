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
#> ℹ Data updated: 2026-12-25 22:55:47 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50877667   1-50877667 50877667-1-22… Prev… Bruins … New York I… 2026-12-25T0…
#>  2 50877666   1-50877666 50877666-1-22… Prev… Predato… Detroit Re… 2026-12-25T0…
#>  3 50877665   1-50877665 50877665-1-22… Prev… Jets ta… Winnipeg J… 2026-12-25T0…
#>  4 50877664   1-50877664 50877664-1-22… Prev… Kings h… Utah Mammo… 2026-12-25T0…
#>  5 50877663   1-50877663 50877663-1-22… Prev… Maple L… Toronto Ma… 2026-12-25T0…
#>  6 50877662   1-50877662 50877662-1-22… Prev… Flames … Vancouver … 2026-12-25T0…
#>  7 50877661   1-50877661 50877661-1-22… Prev… Sharks … Vegas Gold… 2026-12-25T0…
#>  8 50877660   1-50877660 50877660-1-22… Prev… Blue Ja… Columbus B… 2026-12-25T0…
#>  9 50877659   1-50877659 50877659-1-22… Prev… Buffalo… New Jersey… 2026-12-25T0…
#> 10 50877658   1-50877658 50877658-1-22… Prev… Florida… Tampa Bay … 2026-12-25T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
