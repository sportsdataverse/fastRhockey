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
#> ℹ Data updated: 2026-12-11 07:38:20 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50749167   1-50749167 50749167-1-29… Media Washing… Washington… 2026-12-11T0…
#>  2 50749156   1-50749156 50749156-1-21… Recap Cole Hu… — Cole Hut… 2026-12-11T0…
#>  3 50748964   1-50748964 50748964-1-21… Recap Mammoth… — Karel Ve… 2026-12-11T0…
#>  4 50748957   1-50748957 50748957-1-29… Media St. Lou… St. Louis … 2026-12-11T0…
#>  5 50748941   1-50748941 50748941-1-21… Recap Predato… — Ryan O’R… 2026-12-11T0…
#>  6 50748924   1-50748924 50748924-1-29… Media Nashvil… Nashville … 2026-12-11T0…
#>  7 50748500   1-50748500 50748500-1-5-1 Head… Sabres … The Ranger… 2026-12-11T0…
#>  8 50748118   1-50748118 50748118-1-21… Recap Senator… — Andre Bu… 2026-12-11T0…
#>  9 50748005   1-50748005 50748005-1-21… Recap Senneck… — Beckett … 2026-12-11T0…
#> 10 50747991   1-50747991 50747991-1-21… Recap Bruins … — Fraser M… 2026-12-11T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
