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
#> ℹ Data updated: 2026-12-23 05:33:00 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50864978   1-50864978 50864978-1-21… Recap Cutter … — Cutter G… 2026-12-23T0…
#>  2 50864675   1-50864675 50864675-1-5-1 Head… Islande… Islanders … 2026-12-23T0…
#>  3 50864574   1-50864574 50864574-1-21… Recap Scheife… — Mark Sch… 2026-12-23T0…
#>  4 50864525   1-50864525 50864525-1-29… Media Winnipe… Winnipeg J… 2026-12-23T0…
#>  5 50864523   1-50864523 50864523-1-21… Recap Stars b… — Jason Ro… 2026-12-23T0…
#>  6 50864497   1-50864497 50864497-1-29… Media Los Ang… Los Angele… 2026-12-23T0…
#>  7 50864483   1-50864483 50864483-1-21… Recap Adrian … — Adrian K… 2026-12-23T0…
#>  8 50864429   1-50864429 50864429-1-29… Media Calgary… Calgary Fl… 2026-12-23T0…
#>  9 50864261   1-50864261 50864261-1-21… Recap Connor … — Connor M… 2026-12-23T0…
#> 10 50864103   1-50864103 50864103-1-29… Media St. Lou… St. Louis … 2026-12-23T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
