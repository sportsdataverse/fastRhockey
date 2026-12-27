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
#> ℹ Data updated: 2026-12-27 03:50:16 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50888798   1-50888798 50888798-1-21… Recap Alex Tu… — Alex Tuc… 2026-12-27T0…
#>  2 50888643   1-50888643 50888643-1-21… Recap Bolduc … — Zachary … 2026-12-27T0…
#>  3 50888544   1-50888544 50888544-1-21… Recap Morgan … — Morgan B… 2026-12-27T0…
#>  4 50888541   1-50888541 50888541-1-29… Media Toronto… Toronto Ma… 2026-12-27T0…
#>  5 50888485   1-50888485 50888485-1-21… Recap Hall hi… — Logan St… 2026-12-27T0…
#>  6 50888484   1-50888484 50888484-1-29… Media Winnipe… Winnipeg J… 2026-12-27T0…
#>  7 50888472   1-50888472 50888472-1-21… Recap Zacha s… — Pavel Za… 2026-12-27T0…
#>  8 50888445   1-50888445 50888445-1-29… Media New Yor… New York I… 2026-12-27T0…
#>  9 50888441   1-50888441 50888441-1-21… Recap Forsber… — Filip Fo… 2026-12-27T0…
#> 10 50888440   1-50888440 50888440-1-29… Media Detroit… Detroit Re… 2026-12-27T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
