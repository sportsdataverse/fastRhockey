# **Get ESPN MCH / WCH News**

**Get ESPN MCH / WCH News**

## Usage

``` r
espn_mch_news(limit = 50, ...)

espn_wch_news(limit = 50, ...)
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
| col_name      | type      | description                             |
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

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_news()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_news.md);
columns verified against a captured MCH body.

`espn_wch_news()` is the same wrapper for women's college hockey (league
slug `womens-college-hockey`): same arguments, same columns.

## See also

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_news(limit = 10))
#> ── MENS-COLLEGE-HOCKEY News data from ESPN.com ──────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-05 04:45:18 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50688790   1-50688790 50688790-1-29… Media Boston … Boston U. … 2026-12-05T0…
#>  2 50688739   1-50688739 50688739-1-29… Media Dartmou… Dartmouth … 2026-12-05T0…
#>  3 50688469   1-50688469 50688469-1-29… Media Michiga… Michigan S… 2026-12-05T0…
#>  4 50681139   1-50681139 50681139-1-29… Media Michiga… Michigan S… 2026-12-04T0…
#>  5 50679981   1-50679981 50679981-1-5-1 Head… Parents… The parent… 2026-12-04T0…
#>  6 50639072   1-50639072 50639072-1-29… Media Boston … Boston Col… 2026-11-29T2…
#>  7 50637695   1-50637695 50637695-1-29… Media Northea… Northeaste… 2026-11-29T2…
#>  8 50623885   1-50623885 50623885-1-29… Media Cornell… Cornell Bi… 2026-11-28T1…
#>  9 50617422   1-50617422 50617422-1-29… Media St. Clo… St. Cloud … 2026-11-28T0…
#> 10 50617395   1-50617395 50617395-1-29… Media Ohio St… Ohio St. B… 2026-11-28T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
# \donttest{
  try(espn_wch_news(limit = 10))
#> ── WOMENS-COLLEGE-HOCKEY News data from ESPN.com ────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-05 04:45:18 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50688699   1-50688699 50688699-1-29… Media St. Clo… St. Cloud … 2026-12-05T0…
#>  2 50688626   1-50688626 50688626-1-29… Media Wiscons… Wisconsin … 2026-12-05T0…
#>  3 50688262   1-50688262 50688262-1-29… Media Uconn H… Uconn Husk… 2026-12-05T0…
#>  4 50688177   1-50688177 50688177-1-29… Media Cornell… Cornell Bi… 2026-12-05T0…
#>  5 50679750   1-50679750 50679750-1-29… Media Boston … Boston Col… 2026-12-04T0…
#>  6 50637271   1-50637271 50637271-1-29… Media Northea… Northeaste… 2026-11-29T2…
#>  7 50615263   1-50615263 50615263-1-29… Media Yale Bu… Yale Bulld… 2026-11-27T2…
#>  8 50554582   1-50554582 50554582-1-29… Media Quinnip… Quinnipiac… 2026-11-21T2…
#>  9 50553826   1-50553826 50553826-1-29… Media Ohio St… Ohio St. B… 2026-11-21T2…
#> 10 50545822   1-50545822 50545822-1-29… Media Maine B… Maine Blac… 2026-11-21T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
