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
#> ℹ Data updated: 2026-11-30 22:29:33 UTC
#> # A tibble: 10 × 12
#>    article_id now_id     content_key    type  headline description last_modified
#>    <chr>      <chr>      <chr>          <chr> <chr>    <chr>       <chr>        
#>  1 50647279   1-50647279 50647279-1-29… Media Ottawa … Ottawa Sen… 2026-11-30T2…
#>  2 50647273   1-50647273 50647273-1-21… Recap Matinpa… — Nikolas … 2026-11-30T2…
#>  3 50647233   1-50647233 50647233-1-5-1 Head… Penguin… Penguins p… 2026-11-30T2…
#>  4 50646689   1-50646689 50646689-1-5-1 Head… Bruins … The Bruins… 2026-11-30T1…
#>  5 50645600   1-50645600 50645600-1-6-1 Story Fantasy… Begin your… 2026-11-30T1…
#>  6 50574606   1-50574606 50574606-1-6-1 Story Amanda,… Neither Am… 2026-11-30T1…
#>  7 50633397   1-50633397 50633397-1-6-1 Story NHL Ton… Find game … 2026-11-30T1…
#>  8 50643069   1-50643069 50643069-1-22… Prev… Minneso… Minnesota … 2026-11-30T0…
#>  9 50643068   1-50643068 50643068-1-22… Prev… Kings h… Vegas Gold… 2026-11-30T0…
#> 10 50643065   1-50643065 50643065-1-22… Prev… Blackha… Chicago Bl… 2026-11-30T0…
#> # ℹ 5 more variables: published <chr>, byline <chr>, premium <lgl>,
#> #   image_href <chr>, web_href <chr>
# }
```
