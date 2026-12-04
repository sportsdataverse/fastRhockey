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
#> ℹ Data updated: 2026-12-04 02:50:14 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50680767   1-50680767 50680767-1-21… Recap Wedgewo… — Scott We… 2026-12-04T0…
#>  2 50680766   1-50680766 50680766-1-29… Media New Jer… New Jersey… 2026-12-04T0…
#>  3 50680757   1-50680757 50680757-1-29… Media Florida… Florida Pa… 2026-12-04T0…
#>  4 50680666   1-50680666 50680666-1-29… Media Colorad… Colorado A… 2026-12-04T0…
#>  5 50680158   1-50680158 50680158-1-5-1 Head… Source:… The Red Wi… 2026-12-04T0…
#>  6 50679981   1-50679981 50679981-1-5-1 Head… Parents… The parent… 2026-12-04T0…
#>  7 50678753   1-50678753 50678753-1-5-1 Head… Simon E… As Simon E… 2026-12-03T2…
#>  8 50676232   1-50676232 50676232-1-6-1 Story From be… A BMW, a s… 2026-12-03T2…
#>  9 50677580   1-50677580 50677580-1-5-1 Head… Wild's … Quinn Hugh… 2026-12-03T1…
#> 10 50676286   1-50676286 50676286-1-6-1 Story Drivers… Sean looks… 2026-12-03T1…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
