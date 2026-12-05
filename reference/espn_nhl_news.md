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
#> ℹ Data updated: 2026-12-05 19:05:57 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50686185   1-50686185 50686185-1-6-1 Story NHL Ton… "Find game… 2026-12-05T1…
#>  2 50690746   1-50690746 50690746-1-22… Prev… Edmonto… "Edmonton … 2026-12-05T0…
#>  3 50690745   1-50690745 50690745-1-22… Prev… Vancouv… "Dallas St… 2026-12-05T0…
#>  4 50690744   1-50690744 50690744-1-22… Prev… Buffalo… "Buffalo S… 2026-12-05T0…
#>  5 48431082   1-48431082 48431082-1-6-1 Story Which N… "Scotty Bo… 2026-12-05T0…
#>  6 50690149   1-50690149 50690149-1-5-1 Head… Celebri… "A night a… 2026-12-05T1…
#>  7 50690067   1-50690067 50690067-1-21… Recap Cutter … "— Cutter … 2026-12-05T0…
#>  8 50690061   1-50690061 50690061-1-29… Media Seattle… "Seattle K… 2026-12-05T0…
#>  9 50689745   1-50689745 50689745-1-29… Media Buffalo… "Buffalo S… 2026-12-05T0…
#> 10 50689719   1-50689719 50689719-1-21… Recap Zach Be… "— Zach Be… 2026-12-05T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
