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
#> ℹ Data updated: 2027-01-01 01:55:11 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 47539505   1-47539505 47539505-1-6-1 Story Most co… Brent Burn… 2026-12-31T2…
#>  2 50932866   1-50932866 50932866-1-21… Recap Dylan H… — Dylan Ho… 2026-12-31T2…
#>  3 50932847   1-50932847 50932847-1-29… Media St. Lou… St. Louis … 2026-12-31T2…
#>  4 50932552   1-50932552 50932552-1-21… Recap Claude … — Claude G… 2026-12-31T2…
#>  5 50932521   1-50932521 50932521-1-21… Recap Protas … — Aliaksei… 2026-12-31T2…
#>  6 50932519   1-50932519 50932519-1-21… Recap Hurrica… — William … 2026-12-31T2…
#>  7 50932387   1-50932387 50932387-1-21… Recap Canadie… — David Re… 2026-12-31T2…
#>  8 50932386   1-50932386 50932386-1-29… Media Carolin… Carolina H… 2026-12-31T2…
#>  9 50932382   1-50932382 50932382-1-29… Media Montrea… Montreal C… 2026-12-31T2…
#> 10 50932379   1-50932379 50932379-1-29… Media Washing… Washington… 2026-12-31T2…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
