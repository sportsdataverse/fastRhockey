# nhl_arena.R -- shot locations corrected for how each arena's scorer records them, a port of sportsdataverse-py's
# nhl_arena.py (the method of Schuckers and Curro, 2013).

.arena_quantiles <- seq(0.02, 0.98, length.out = 49)
.arena_min_shots <- 500 # offensive-zone shots a rink and its team's road games need
.ARENA_BUBBLE <- 201903 # the 2020 playoffs, all played in Toronto and Edmonton

# Each rink's distance change for one season, shrunk by how much of the spread between rinks is chance.
.arena_shifts <- function(zone) {
  gaps <- list()
  for (team in sort(unique(zone$home_abbr), method = "radix")) {
    home <- zone$distance[zone$home_abbr %in% team]
    road <- zone$distance[zone$away_abbr %in% team]
    if (min(length(home), length(road)) < .arena_min_shots) next
    at <- unname(stats::quantile(home, .arena_quantiles))
    spread <- function(v) mean((v - mean(v))^2) / length(v)
    gaps[[team]] <- list(at = at, by = unname(stats::quantile(road, .arena_quantiles)) - at,
                         noise = spread(home) + spread(road))
  }
  if (length(gaps) < 2) {
    return(list())
  }
  between <- stats::var(vapply(gaps, function(g) mean(g$by), numeric(1)))
  noise <- mean(vapply(gaps, `[[`, numeric(1), "noise"))
  keep <- if (between > 0) max(0, 1 - noise / between) else 0
  lapply(gaps, function(g) list(at = g$at, by = g$by * keep))
}

# Linear interpolation, flat past the ends. Repeated `at` values keep their own `by` (approx() would average them).
.interpolate <- function(x, at, by) {
  j <- findInterval(x, at)
  inside <- pmin(pmax(j, 1L), length(at) - 1L)
  y <- by[inside] + (by[inside + 1L] - by[inside]) / (at[inside + 1L] - at[inside]) * (x - at[inside])
  ifelse(j < 1, by[1], ifelse(j >= length(at), by[length(at)], y))
}

#' **Arena-adjusted shot locations**
#'
#' @description Shot distance and location with each arena's recording habit
#'   taken out. NHL shot locations are entered by hand, and some buildings place
#'   shots nearer the net than others: 1.5 feet in the average rink of 2009-10,
#'   0.4 feet in 2025-26. A port of sportsdataverse-py's
#'   `nhl_arena_adjusted_shots()` and `pwhl_arena_adjusted_shots()`.
#'
#'   The method is Schuckers and Curro's (2013): the distances recorded in a
#'   team's home games are matched, quantile by quantile, to those in the same
#'   team's road games, and the shot is moved along its own line to the net. Each
#'   season is fitted on its own, and every rink's change is shrunk by the share
#'   of the spread between rinks that chance explains, so a season whose rinks
#'   agree is left almost alone.
#'
#' @param pbp Plays of one or more whole seasons: [load_nhl_pbp_full()] rows for
#'   `nhl_arena_adjusted_shots()`, [load_pwhl_pbp()] rows for
#'   `pwhl_arena_adjusted_shots()`. A rink with fewer than 500 offensive-zone
#'   shots, or a team with fewer on the road, is not changed.
#'
#' @return A tibble, one row per unblocked shot with a location (on goal, in the
#'   PWHL). Shots from outside the offensive zone or behind the goal line, and
#'   those of the 2020 playoffs, keep their location. No shot is moved past the
#'   boards.
#'
#'    |col_name                |type    |description |
#'    |:-----------------------|:-------|:-----------|
#'    |game_id                 |integer |The game's id. |
#'    |event_id                |integer |Event id, unique within a game; the one [nhl_shot_value()] or [pwhl_shot_value()] gives the play. |
#'    |distance                |double  |Feet to the middle of the goal line, as recorded. |
#'    |arena_adjusted_distance |double  |The same, corrected. |
#'    |arena_adjusted_x        |double  |Corrected x, on the rink as `x_fixed` is. |
#'    |arena_adjusted_y        |double  |Corrected y. |
#'    |arena_adjusted_x_abs    |double  |`arena_adjusted_x` without its sign. |
#'    |arena_adjusted_y_abs    |double  |`arena_adjusted_y` without its sign. |
#'
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   shots <- nhl_arena_adjusted_shots(load_nhl_pbp_full(2012))
#'   summary(shots$arena_adjusted_distance - shots$distance)
#' })
nhl_arena_adjusted_shots <- function(pbp) {
  .need_columns(pbp, c("game_id", "season", "event_id", "event_type", "event_team_abbr", "home_abbr", "away_abbr",
                       "x_fixed", "y_fixed"), "pbp", "Pass {.fn load_nhl_pbp_full} output.")
  s <- as.data.frame(pbp)
  s <- s[s$event_type %in% .shot_unblocked & !is.na(s$x_fixed) & !is.na(s$y_fixed), ]
  own <- ifelse((as.character(s$event_team_abbr) == as.character(s$home_abbr)) %in% TRUE, 1, -1)
  game <- .as_num_id(s$game_id)
  shots <- data.frame(home_abbr = as.character(s$home_abbr), away_abbr = as.character(s$away_abbr),
                      x = as.numeric(s$x_fixed) * own, y = as.numeric(s$y_fixed))
  shots$distance <- sqrt((89 - shots$x)^2 + shots$y^2)
  zone <- shots$x > .BLUE_LINE_X & shots$x < 89 & game %/% 10000 != .ARENA_BUBBLE
  change <- numeric(nrow(shots))
  # season by season, in the order they come
  order_out <- integer()
  for (rows in split(seq_len(nrow(s)), factor(as.character(s$season), unique(as.character(s$season))))) {
    order_out <- c(order_out, rows)
    moves <- .arena_shifts(shots[rows[zone[rows]], ])
    for (team in names(moves)) {
      here <- rows[zone[rows] & shots$home_abbr[rows] %in% team]
      change[here] <- .interpolate(shots$distance[here], moves[[team]]$at, moves[[team]]$by)
    }
  }
  # out along its line a shot stops at the side boards, unless it was recorded past them
  wide <- abs(shots$y)
  most <- ifelse(wide > 0, shots$distance * pmax(42.5 / wide, 1), Inf)
  moved <- pmin(pmax(shots$distance + change, 0), most)
  scale <- ifelse(shots$distance > 0, moved / shots$distance, 1)
  x <- (89 - (89 - shots$x) * scale) * own
  y <- shots$y * scale
  tibble::tibble(
    game_id = .as_int_id(s$game_id), event_id = .as_int_id(s$event_id), distance = shots$distance,
    arena_adjusted_distance = moved, arena_adjusted_x = x, arena_adjusted_y = y, arena_adjusted_x_abs = abs(x),
    arena_adjusted_y_abs = abs(y)
  )[order_out, ]
}
