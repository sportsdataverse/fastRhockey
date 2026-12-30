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
#> ℹ Data updated: 2026-12-30 07:08:19 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50917707   1-50917707 50917707-1-21… Recap Easton … — Easton C… 2026-12-30T0…
#>  2 50917585   1-50917585 50917585-1-29… Media Toronto… Toronto Ma… 2026-12-30T0…
#>  3 50917527   1-50917527 50917527-1-21… Recap Grubaue… — Jordan E… 2026-12-30T0…
#>  4 50917352   1-50917352 50917352-1-29… Media Philade… Philadelph… 2026-12-30T0…
#>  5 50917171   1-50917171 50917171-1-21… Recap Mammoth… — Nick Sch… 2026-12-30T0…
#>  6 50917132   1-50917132 50917132-1-5-1 Head… Filip F… Filip Fors… 2026-12-30T0…
#>  7 50917085   1-50917085 50917085-1-29… Media St. Lou… St. Louis … 2026-12-30T0…
#>  8 50917084   1-50917084 50917084-1-29… Media New Jer… New Jersey… 2026-12-30T0…
#>  9 50917075   1-50917075 50917075-1-21… Recap Makar b… — Cale Mak… 2026-12-30T0…
#> 10 47539505   1-47539505 47539505-1-6-1 Story Most co… Brent Burn… 2026-12-30T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
