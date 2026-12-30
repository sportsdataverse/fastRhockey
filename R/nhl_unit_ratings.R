.unit_empty <- function() {
  tibble::tibble(
    team = character(), unit_ids = character(), unit_players = character(), toi_minutes = double(),
    on_ice_xgf = double(), on_ice_xga = double(), on_ice_xgf_pct = double(), summed_rapm = double(),
    unit_value = double()
  )
}

# Minutes together at which a unit's rating is half its own and half its team's mean (sdv-py
# _SHRINKAGE_K_MINUTES: a round number, not a fitted one).
.UNIT_SHRINK_MINUTES <- 30

# sdv-py _positions(): F, D or G by player id, the last row a player has.
.skater_positions <- function(players, arg = "players", call = rlang::caller_env()) {
  column <- intersect(c("position", "position_code"), names(players))
  if (length(column) == 0 || !"player_id" %in% names(players)) {
    cli::cli_abort("{.arg {arg}} needs {.field player_id} and {.field position} or {.field position_code}.",
                   call = call)
  }
  id <- .as_int_id(players$player_id)
  pos <- toupper(as.character(players[[column[1]]]))
  keep <- which(!is.na(id) & !is.na(pos))
  keep <- keep[!duplicated(id[keep], fromLast = TRUE)]
  pos <- pos[keep]
  stats::setNames(ifelse(pos == "G", "G", ifelse(endsWith(pos, "D"), "D", "F")), id[keep])
}

.last_names <- function(players) {
  name <- if ("last_name" %in% names(players)) {
    as.character(players$last_name)
  } else if ("full_name" %in% names(players)) {
    sub("^[^ ]* ?", "", as.character(players$full_name))
  } else {
    return(character())
  }
  id <- .as_int_id(players$player_id)
  keep <- which(!is.na(id) & !is.na(name))
  keep <- keep[!duplicated(id[keep], fromLast = TRUE)]
  stats::setNames(name[keep], id[keep])
}

# sdv-py _with_unlisted(): the position of a skater the rosters leave out, read off who they play with at five a side.
# A line is three forwards and a pair two defenders, so the one unlisted skater of a five is whichever it lacks; one
# placed can settle the next. A forward when nothing says.
.place_unlisted <- function(pos, stints) {
  .place_fives(pos, c(stints$home_ids, stints$away_ids),
               rep(ifelse(stints$strength_state %in% "5v5", as.numeric(stints$duration), 0), 2), "players")
}

.place_fives <- function(pos, fives, seconds, arg) {
  unlisted <- setdiff(sort(unique(unlist(fives))), as.integer(names(pos)))
  if (length(unlisted) == 0) {
    return(pos)
  }
  use <- which(lengths(fives) == 5 & seconds > 0)
  five <- matrix(as.character(unlist(fives[use])), ncol = 5, byrow = TRUE)
  has_gap <- rowSums(matrix(five %in% as.character(unlisted), ncol = 5)) > 0
  five <- five[has_gap, , drop = FALSE]
  weight <- seconds[use][has_gap]
  repeat {
    at <- matrix(pos[five], ncol = 5)
    one <- which(rowSums(is.na(at)) == 1)
    n_d <- rowSums(at == "D", na.rm = TRUE)[one]
    n_f <- rowSums(at == "F", na.rm = TRUE)[one]
    lacks <- ifelse(n_d == 1 & n_f == 3, "D", ifelse(n_d == 2 & n_f == 2, "F", NA))
    vote <- !is.na(lacks)
    if (!any(vote)) break
    one <- one[vote]
    who <- t(five[one, , drop = FALSE])[t(is.na(at[one, , drop = FALSE]))]
    for_d <- tapply(ifelse(lacks[vote] == "D", weight[one], -weight[one]), who, sum)
    pos[names(for_d)] <- ifelse(for_d > 0, "D", "F")
  }
  known <- pos[as.character(unlisted)]
  shown <- utils::head(paste0(unlisted, ifelse(is.na(known), " (unknown, read as F)", paste0(" (", known, ")"))), 10)
  n <- length(unlisted)
  cli::cli_warn(c(
    "{n} skater{?s} {?has/have} no position in {.arg {arg}}. Read from who they played with: {shown}{if (n > 10) ' and more'}.",
    "i" = "Pass rosters that list them to be sure."
  ))
  pos[as.character(unlisted[is.na(known)])] <- "F"
  pos
}

#' **NHL line and defense-pair ratings**
#'
#' @description Forward lines and defense pairs: the expected goals for and
#'   against while they were on the ice, and a rating that sums their members'
#'   [nhl_skater_rapm()] and shrinks it toward the team's mean by time together.
#'   A port of sportsdataverse-py's `nhl_unit_ratings()`.
#'
#'   Pass `players`. With the positions, a unit is the three forwards, or the
#'   two defenders, a side has on the ice, credited with everything that
#'   happened. Without them nobody's position is known, so a unit is any three
#'   (or two) of the skaters on the ice, defenders among them, and each
#'   interval's expected goals are split evenly over those combinations.
#'
#' @inheritParams nhl_special_teams_value
#' @param unit_type `"forward_line"` (three skaters) or `"defense_pair"` (two).
#' @param min_toi Minutes together a unit needs to be listed.
#' @param players [load_nhl_rosters()] rows: positions and names. A skater they
#'   leave out is placed by who they played with at 5v5, with a warning that
#'   names them. The `"v2"` model also reads the shooters from them.
#' @param strength_states The `strength_state` values a unit's time, expected
#'   goals and members' ratings are read from; `NULL` uses every state (a
#'   power-play trio then outranks the best 5v5 line).
#'
#' @return A tibble, one row per team and unit, in decreasing `unit_value`:
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |team           |character |Team abbreviation. |
#'    |unit_ids       |character |The members' ids, ascending, joined by `-`. |
#'    |unit_players   |character |Their last names in that order; the id where `players` has none. |
#'    |toi_minutes    |double    |Minutes together. |
#'    |on_ice_xgf     |double    |Expected goals for while on the ice. |
#'    |on_ice_xga     |double    |Expected goals against while on the ice. |
#'    |on_ice_xgf_pct |double    |`on_ice_xgf` as a share of both. |
#'    |summed_rapm    |double    |Sum of the members' `xg_rapm`. |
#'    |unit_value     |double    |`summed_rapm` shrunk toward the mean of the team's listed units. |
#'
#' @seealso [nhl_skater_rapm()], [nhl_build_stints()], and
#'   [load_nhl_unit_ratings()] for the published seasons.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and rosters, and the shot models.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   shifts <- load_nhl_shifts(2026)
#'   games <- unique(pbp$game_id)[1:60]
#'   head(nhl_unit_ratings(pbp[pbp$game_id %in% games, ],
#'                         shifts[shifts$game_id %in% games, ],
#'                         players = load_nhl_rosters(2026)))
#' })
nhl_unit_ratings <- function(pbp, shifts, unit_type = "forward_line", min_toi = 20,
                             players = NULL, strength_states = "5v5",
                             xg_scored = FALSE, xg_model = NULL) {
  xg_model <- .impact_shot_model(pbp, xg_scored, xg_model)
  if (!(is.character(unit_type) && length(unit_type) == 1L && unit_type %in% c("forward_line", "defense_pair"))) {
    cli::cli_abort("{.arg unit_type} must be {.val forward_line} or {.val defense_pair}.")
  }
  pos <- if (!is.null(players)) .skater_positions(players)
  if (NROW(pbp) == 0 || NROW(shifts) == 0) {
    return(.unit_empty())
  }
  rlang::check_installed("Matrix", reason = "to fit the RAPM ridge.")
  scored <- .impact_score_shots(pbp, xg_scored, xg_model, players)
  stints <- nhl_build_stints(shifts, .by_event_idx(scored))
  rapm <- .rapm_fit(stints, lam = NULL, strength_states = strength_states, lambda_grid = .RAPM_GRID)
  if (!is.null(pos)) pos <- .place_unlisted(pos, stints)
  if (!is.null(strength_states)) stints <- stints[stints$strength_state %in% strength_states, ]
  stints <- stints[stints$duration > 0, ]
  if (nrow(stints) == 0 || nrow(rapm) == 0) {
    return(.unit_empty())
  }
  size <- if (unit_type == "forward_line") 3L else 2L
  units <- .unit_totals(stints, .game_teams(scored), size, pos)
  units <- units[units$toi / 60 >= min_toi, , drop = FALSE]
  if (nrow(units) == 0) {
    return(.unit_empty())
  }
  members <- as.matrix(units[, paste0("p", seq_len(size)), drop = FALSE])
  rating <- matrix(rapm$xg_rapm[match(members, rapm$player_id)], ncol = size)
  rating[is.na(rating)] <- 0
  names <- if (is.null(players)) character() else .last_names(players)
  label <- matrix(unname(names[as.character(members)]), ncol = size)
  label[is.na(label)] <- as.character(members)[is.na(label)]
  joined <- function(m) do.call(paste, c(lapply(seq_len(size), function(i) m[, i]), sep = "-"))
  total <- units$xgf + units$xga
  out <- tibble::tibble(
    team = units$team, unit_ids = joined(members), unit_players = joined(label), toi_minutes = units$toi / 60,
    on_ice_xgf = units$xgf, on_ice_xga = units$xga,
    on_ice_xgf_pct = ifelse(total > 0, units$xgf / total, 0.5), summed_rapm = rowSums(rating)
  )
  w <- out$toi_minutes / (out$toi_minutes + .UNIT_SHRINK_MINUTES)
  out$unit_value <- w * out$summed_rapm + (1 - w) * stats::ave(out$summed_rapm, out$team)
  out[order(-out$unit_value, out$team, out$unit_ids, method = "radix"), ]
}

# game_id -> its two teams, from the first play that names the home side.
.game_teams <- function(scored) {
  s <- scored[!is.na(scored$home_abbr), , drop = FALSE]
  gid <- .as_num_id(s$game_id)
  first <- !duplicated(gid)
  list(game = gid[first], home = as.character(s$home_abbr[first]), away = as.character(s$away_abbr[first]))
}

# Seconds and xG of every unit: one row per team and set of `size` skaters.
.unit_totals <- function(stints, teams, size, pos) {
  at <- match(.as_num_id(stints$game_id), teams$game)
  side <- function(ids, team, other, xgf, xga) {
    team <- ifelse(is.na(at), other, team[at])
    n_stint <- length(ids)
    long <- data.table::data.table(row = rep(seq_len(n_stint), lengths(ids)), id = as.integer(unlist(ids)))
    if (!is.null(pos)) {
      want <- if (size == 3L) "F" else "D"
      long <- long[pos[as.character(long$id)] == want, ]
    }
    n <- tabulate(long$row, nbins = n_stint)
    # exactly three forwards or two defenders: four forwards are no line
    sizes <- if (is.null(pos)) setdiff(unique(n[n >= size]), 0L) else size
    lapply(sizes, function(k) {
      rows <- which(n == k)
      if (length(rows) == 0) return(NULL)
      ids_k <- matrix(long$id[n[long$row] == k], nrow = k)
      combos <- utils::combn(k, size)
      do.call(rbind, lapply(seq_len(ncol(combos)), function(j) {
        m <- ids_k[combos[, j], , drop = FALSE]
        out <- data.table::data.table(team = team[rows])
        for (i in seq_len(size)) data.table::set(out, j = paste0("p", i), value = m[i, ])
        data.table::set(out, j = "toi", value = as.numeric(stints$duration[rows]))
        data.table::set(out, j = "xgf", value = xgf[rows] / ncol(combos))
        data.table::set(out, j = "xga", value = xga[rows] / ncol(combos))
        out
      }))
    })
  }
  parts <- data.table::rbindlist(c(
    side(stints$home_ids, teams$home, "home", stints$xgf_home, stints$xgf_away),
    side(stints$away_ids, teams$away, "away", stints$xgf_away, stints$xgf_home)
  ))
  if (nrow(parts) == 0) {
    return(data.frame(team = character(), toi = double(), xgf = double(), xga = double()))
  }
  keys <- c("team", paste0("p", seq_len(size)))
  as.data.frame(parts[, lapply(.SD, sum), by = keys, .SDcols = c("toi", "xgf", "xga")])
}
