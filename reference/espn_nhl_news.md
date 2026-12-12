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
#> ℹ Data updated: 2026-12-12 04:03:43 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50757009   1-50757009 50757009-1-21… Recap Aho sco… — Sebastia… 2026-12-12T0…
#>  2 50757000   1-50757000 50757000-1-29… Media New Yor… New York I… 2026-12-12T0…
#>  3 50756948   1-50756948 50756948-1-29… Media New Yor… New York R… 2026-12-12T0…
#>  4 50756944   1-50756944 50756944-1-21… Recap Cuylle … — Will Cuy… 2026-12-12T0…
#>  5 50756868   1-50756868 50756868-1-29… Media Calgary… Calgary Fl… 2026-12-12T0…
#>  6 50756851   1-50756851 50756851-1-21… Recap Tyson F… — Tyson Fo… 2026-12-12T0…
#>  7 49299647   1-49299647 49299647-1-6-1 Story Fantasy… Zach Weren… 2026-12-11T2…
#>  8 50754158   1-50754158 50754158-1-5-1 Head… Golden … Bill Foley… 2026-12-11T2…
#>  9 50754051   1-50754051 50754051-1-5-1 Head… Capital… Capitals o… 2026-12-11T2…
#> 10 50751445   1-50751445 50751445-1-5-1 Head… Connor … Connor McD… 2026-12-11T1…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
