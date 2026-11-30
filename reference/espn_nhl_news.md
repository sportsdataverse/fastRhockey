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
#> ℹ Data updated: 2026-11-30 10:54:48 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50643069   1-50643069 50643069-1-22… Prev… Minneso… Minnesota … 2026-11-30T0…
#>  2 50643068   1-50643068 50643068-1-22… Prev… Kings h… Vegas Gold… 2026-11-30T0…
#>  3 50643065   1-50643065 50643065-1-22… Prev… Blackha… Chicago Bl… 2026-11-30T0…
#>  4 50643064   1-50643064 50643064-1-22… Prev… Bruins … Colorado A… 2026-11-30T0…
#>  5 50643063   1-50643063 50643063-1-22… Prev… Red Win… Calgary Fl… 2026-11-30T0…
#>  6 50643062   1-50643062 50643062-1-22… Prev… Stars p… Dallas Sta… 2026-11-30T0…
#>  7 50643061   1-50643061 50643061-1-22… Prev… Canucks… Vancouver … 2026-11-30T0…
#>  8 50643060   1-50643060 50643060-1-22… Prev… Oilers … Buffalo Sa… 2026-11-30T0…
#>  9 50643059   1-50643059 50643059-1-22… Prev… Florida… Florida Pa… 2026-11-30T0…
#> 10 50643058   1-50643058 50643058-1-22… Prev… Devils … San Jose S… 2026-11-30T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
