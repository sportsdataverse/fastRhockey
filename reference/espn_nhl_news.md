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
#> ℹ Data updated: 2026-12-05 04:46:09 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50689189   1-50689189 50689189-1-21… Recap Snugger… — Jimmy Sn… 2026-12-05T0…
#>  2 50689171   1-50689171 50689171-1-29… Media Chicago… Chicago Bl… 2026-12-05T0…
#>  3 50688856   1-50688856 50688856-1-29… Media San Jos… San Jose S… 2026-12-05T0…
#>  4 50688774   1-50688774 50688774-1-21… Recap Marchme… — Mason Ma… 2026-12-05T0…
#>  5 50687875   1-50687875 50687875-1-5-1 Head… Predato… Defenseman… 2026-12-05T0…
#>  6 50683712   1-50683712 50683712-1-6-1 Story Winners… The defens… 2026-12-04T1…
#>  7 41828185   1-41828185 41828185-1-6-1 Story Goalie … Igor Shest… 2026-12-04T1…
#>  8 50677286   1-50677286 50677286-1-6-1 Story NHL Pow… Carolina r… 2026-12-04T1…
#>  9 50502384   1-50502384 50502384-1-6-1 Story The Con… Follow alo… 2026-12-04T1…
#> 10 50676163   1-50676163 50676163-1-6-1 Story NHL Ton… Find game … 2026-12-04T1…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
