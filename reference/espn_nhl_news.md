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
#> ℹ Data updated: 2026-12-22 02:26:25 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50852332   1-50852332 50852332-1-5-1 Head… Jim Hil… "Toronto c… 2026-12-22T0…
#>  2 50852123   1-50852123 50852123-1-5-1 Head… Califor… "Californi… 2026-12-21T2…
#>  3 50851695   1-50851695 50851695-1-21… Recap Thompso… "— Logan T… 2026-12-21T2…
#>  4 50851398   1-50851398 50851398-1-29… Media Washing… "Washingto… 2026-12-21T2…
#>  5 50850841   1-50850841 50850841-1-5-1 Head… Rangers… "The Range… 2026-12-21T2…
#>  6 50849421   1-50849421 50849421-1-6-1 Story Fantasy… "Begin you… 2026-12-21T1…
#>  7 50836914   1-50836914 50836914-1-6-1 Story NHL Ton… "Find game… 2026-12-21T1…
#>  8 50502384   1-50502384 50502384-1-6-1 Story The Con… "Follow al… 2026-12-21T1…
#>  9 50846709   1-50846709 50846709-1-22… Prev… Boston … "Boston Br… 2026-12-21T0…
#> 10 50846708   1-50846708 50846708-1-22… Prev… Predato… "Winnipeg … 2026-12-21T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
