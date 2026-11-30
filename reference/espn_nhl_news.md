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
#> ℹ Data updated: 2026-11-30 02:04:54 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50640211   1-50640211 50640211-1-29… Media Vancouv… Vancouver … 2026-11-30T0…
#>  2 50640183   1-50640183 50640183-1-21… Recap Morgan … — Morgan G… 2026-11-30T0…
#>  3 50639950   1-50639950 50639950-1-5-1 Head… Blue Ja… Blue Jacke… 2026-11-30T0…
#>  4 50637794   1-50637794 50637794-1-21… Recap Kaiser'… — Wyatt Ka… 2026-11-29T2…
#>  5 50637766   1-50637766 50637766-1-29… Media Minneso… Minnesota … 2026-11-29T2…
#>  6 50502384   1-50502384 50502384-1-6-1 Story The Con… Follow alo… 2026-11-29T1…
#>  7 50631611   1-50631611 50631611-1-5-1 Head… Ducks' … Cutter Gau… 2026-11-29T1…
#>  8 50627324   1-50627324 50627324-1-6-1 Story NHL Ton… Find game … 2026-11-29T1…
#>  9 50630751   1-50630751 50630751-1-22… Prev… Predato… Ottawa Sen… 2026-11-29T0…
#> 10 50630750   1-50630750 50630750-1-22… Prev… Hurrica… Carolina H… 2026-11-29T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
