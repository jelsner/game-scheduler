# app.R
# DDC / Escape!! ranked pairings + scoring (4-19 players)
# Field-proofed: autosave to LocalStorage, autoreconnect, heartbeat keep-alive,
# round-based per-player differentials, two-court rounds collapsed by round.

library(shiny)
library(shinyjs)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(DT)
library(jsonlite)
library(googlesheets4)

if (file.exists(".Renviron")) {
  readRenviron(".Renviron")
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# ---------- Helpers ------------------------------------------------------------

google_service_account_email <- function() {
  sa <- Sys.getenv("GOOGLE_SERVICE_ACCOUNT_JSON", "")
  if (!nzchar(sa)) sa <- "secrets/game-scheduler-service-account.json"
  if (file.exists(sa)) {
    email <- tryCatch(jsonlite::fromJSON(sa)$client_email, error = function(e) NULL)
    if (!is.null(email) && nzchar(email)) return(email)
  }
  "ddc-scheduler@game-scheduler-501709.iam.gserviceaccount.com"
}

short_player_name <- function(name) {
  purrr::map_chr(name, function(x) {
    parts <- str_split(str_squish(x), "\\s+")[[1]]
    if (length(parts) < 2) return(parts[1])
    paste(parts[1], paste0(str_sub(parts[2], 1, 1), "."))
  })
}

# Keep player indices so we can derive byes automatically
mk_games_df <- function(p, specs) {
  rounds <- purrr::map_int(specs, ~ as.integer(.x$round))
  courts <- purrr::map_int(specs, ~ if (is.null(.x$court)) 1L else as.integer(.x$court))
  teamA_i <- lapply(specs, `[[`, "A")
  teamB_i <- lapply(specs, `[[`, "B")
  
  tibble(
    game_id = seq_along(specs),
    round   = rounds,
    court   = courts,
    A_idx   = I(teamA_i),
    B_idx   = I(teamB_i)
  ) %>%
    mutate(
      teamA = purrr::map_chr(A_idx, ~ paste(p[.x], collapse = " / ")),
      teamB = purrr::map_chr(B_idx, ~ paste(p[.x], collapse = " / ")),
      teamA_display = purrr::map_chr(A_idx, ~ paste(short_player_name(p[.x]), collapse = " / ")),
      teamB_display = purrr::map_chr(B_idx, ~ paste(short_player_name(p[.x]), collapse = " / ")),
      count_in_standings = TRUE
    ) %>%
    select(game_id, round, court, A_idx, B_idx, teamA, teamB, teamA_display, teamB_display, count_in_standings)
}

# Derive byes per round from which players appear in games that round
compute_byes_from_games <- function(p, games_df) {
  rounds <- sort(unique(games_df$round))
  out <- purrr::map_dfr(rounds, function(r) {
    used_idx <- sort(unique(unlist(c(games_df$A_idx[games_df$round == r],
                                     games_df$B_idx[games_df$round == r]))))
    bye_idx <- setdiff(seq_along(p), used_idx)
    tibble(
      round = r,
      byes  = if (length(bye_idx) == 0) NA_character_
      else paste(short_player_name(p[bye_idx]), collapse = ", ")
    )
  }) %>% dplyr::filter(!is.na(byes))
  if (nrow(out) == 0) return(NULL)
  out
}

# ---------- Pairing Logic (your exact templates) -------------------------------

make_schedule <- function(players) {
  n <- length(players); p <- players
  games <- NULL
  
  if (n == 4) {
    specs <- list(
      list(round=1, court=1, A=c(1,2), B=c(3,4)),
      list(round=2, court=1, A=c(1,3), B=c(2,4)),
      list(round=3, court=1, A=c(1,4), B=c(2,3))
    )
  } else if (n == 5) {
    specs <- list(
      list(round=1, court=1, A=c(1,2), B=c(3,5)),
      list(round=2, court=1, A=c(1,3), B=c(4,5)),
      list(round=3, court=1, A=c(2,5), B=c(3,4)),
      list(round=4, court=1, A=c(1,5), B=c(2,4)),
      list(round=5, court=1, A=c(1,4), B=c(2,3))
    )
  } else if (n == 6) {
    specs <- list(
      list(round=1, court=1, A=c(1,3), B=c(5,6)),
      list(round=2, court=1, A=c(1,2), B=c(3,4)),
      list(round=3, court=1, A=c(3,5), B=c(2,6)),
      list(round=4, court=1, A=c(1,5), B=c(2,4)),
      list(round=5, court=1, A=c(4,5), B=c(3,6)),
      list(round=6, court=1, A=c(1,6), B=c(2,5)),
      list(round=7, court=1, A=c(1,4), B=c(2,3))
    )
  } else if (n == 7) {
    specs <- list(
      list(round=1,  court=1, A=c(4,6), B=c(3,7)),
      list(round=2,  court=1, A=c(1,5), B=c(2,4)),
      list(round=3,  court=1, A=c(2,5), B=c(6,7)),
      list(round=4,  court=1, A=c(1,7), B=c(4,5)),
      list(round=5,  court=1, A=c(2,6), B=c(3,5)),
      list(round=6,  court=1, A=c(1,6), B=c(3,4)),
      list(round=7,  court=1, A=c(1,3), B=c(5,7)),
      list(round=8,  court=1, A=c(2,7), B=c(3,6)),
      list(round=9,  court=1, A=c(5,6), B=c(4,7)),
      list(round=10, court=1, A=c(1,4), B=c(2,3))
    )
  } else if (n == 8) {
    specs <- list(
      list(round=1, court=1, A=c(1,3), B=c(6,8)),
      list(round=1, court=2, A=c(2,4), B=c(5,7)),
      list(round=2, court=1, A=c(1,6), B=c(4,7)),
      list(round=2, court=2, A=c(3,8), B=c(2,5)),
      list(round=3, court=1, A=c(1,2), B=c(7,8)),
      list(round=3, court=2, A=c(3,4), B=c(5,6)),
      list(round=4, court=1, A=c(1,5), B=c(2,6)),
      list(round=4, court=2, A=c(4,8), B=c(3,7)),
      list(round=5, court=1, A=c(1,8), B=c(4,5)),
      list(round=5, court=2, A=c(2,7), B=c(3,6)),
      list(round=6, court=1, A=c(1,7), B=c(3,5)),
      list(round=6, court=2, A=c(4,6), B=c(2,8)),
      list(round=7, court=1, A=c(1,4), B=c(2,3)),
      list(round=7, court=2, A=c(6,7), B=c(5,8))
    )
  } else if (n == 9) {
    specs <- list(
      list(round=1,  court=2, A=c(4,9), B=c(5,8)),
      list(round=2,  court=1, A=c(1,2), B=c(8,9)),
      list(round=2,  court=2, A=c(3,4), B=c(5,7)),
      list(round=3,  court=1, A=c(1,3), B=c(6,8)),
      list(round=3,  court=2, A=c(2,5), B=c(7,9)),
      list(round=4,  court=1, A=c(1,9), B=c(3,7)),
      list(round=4,  court=2, A=c(2,8), B=c(4,6)),
      list(round=5,  court=1, A=c(2,9), B=c(3,8)),
      list(round=5,  court=2, A=c(4,7), B=c(5,6)),
      list(round=6,  court=1, A=c(1,8), B=c(4,5)),
      list(round=6,  court=2, A=c(2,7), B=c(3,6)),
      list(round=7,  court=1, A=c(1,7), B=c(2,6)),
      list(round=7,  court=2, A=c(3,9), B=c(4,8)),
      list(round=8,  court=1, A=c(1,5), B=c(2,4)),
      list(round=8,  court=2, A=c(6,9), B=c(7,8)),
      list(round=9,  court=1, A=c(1,4), B=c(2,3)),
      list(round=9,  court=2, A=c(5,9), B=c(6,7)),
      list(round=10, court=2, A=c(1,6), B=c(3,5))
    )
  } else if (n == 10) {
    specs <- list(
      list(round=1,  court=1, A=c(1,3), B=c(6,9)),
      list(round=1,  court=2, A=c(2,5), B=c(8,10)),
      list(round=2,  court=1, A=c(1,7), B=c(3,4)),
      list(round=2,  court=2, A=c(6,8), B=c(5,10)),
      list(round=3,  court=1, A=c(2,6), B=c(3,5)),
      list(round=3,  court=2, A=c(4,7), B=c(9,10)),
      list(round=4,  court=1, A=c(1,6), B=c(7,8)),
      list(round=4,  court=2, A=c(5,9), B=c(4,10)),
      list(round=5,  court=1, A=c(2,10), B=c(3,9)),
      list(round=5,  court=2, A=c(4,8),  B=c(5,7)),
      list(round=6,  court=1, A=c(1,9),  B=c(4,6)),
      list(round=6,  court=2, A=c(2,8),  B=c(3,7)),
      list(round=7,  court=1, A=c(1,10), B=c(3,8)),
      list(round=7,  court=2, A=c(2,9),  B=c(5,6)),
      list(round=8,  court=1, A=c(3,10), B=c(6,7)),
      list(round=8,  court=2, A=c(5,8),  B=c(4,9)),
      list(round=9,  court=1, A=c(1,8),  B=c(2,7)),
      list(round=9,  court=2, A=c(3,6),  B=c(4,5)),
      list(round=10, court=1, A=c(1,5),  B=c(2,4)),
      list(round=10, court=2, A=c(7,10), B=c(8,9)),
      list(round=11, court=1, A=c(1,4),  B=c(2,3)),
      list(round=11, court=2, A=c(6,10), B=c(7,9))
    )
  } else if (n == 11) {
    specs <- list(
      list(round=1,  court=1, A=c(1,3),  B=c(9,11)),
      list(round=2,  court=1, A=c(1,8),  B=c(4,5)),
      list(round=2,  court=2, A=c(2,7),  B=c(3,6)),
      list(round=3,  court=1, A=c(8,11), B=c(9,10)),
      list(round=3,  court=2, A=c(1,7),  B=c(2,5)),
      list(round=4,  court=1, A=c(7,11), B=c(8,10)),
      list(round=4,  court=2, A=c(1,6),  B=c(3,4)),
      list(round=5,  court=1, A=c(4,9),  B=c(10,11)),
      list(round=5,  court=2, A=c(2,6),  B=c(3,5)),
      list(round=6,  court=1, A=c(7,10), B=c(8,9)),
      list(round=6,  court=2, A=c(1,5),  B=c(2,4)),
      list(round=7,  court=1, A=c(3,9),  B=c(4,7)),
      list(round=7,  court=2, A=c(5,11), B=c(6,10)),
      list(round=8,  court=1, A=c(1,11), B=c(4,8)),
      list(round=8,  court=2, A=c(2,10), B=c(5,7)),
      list(round=9,  court=1, A=c(3,11), B=c(4,10)),
      list(round=9,  court=2, A=c(5,9),  B=c(6,8)),
      list(round=10, court=1, A=c(1,9),  B=c(3,7)),
      list(round=10, court=2, A=c(2,8),  B=c(4,6)),
      list(round=11, court=1, A=c(2,11), B=c(6,7)),
      list(round=11, court=2, A=c(3,10), B=c(5,8)),
      list(round=12, court=1, A=c(1,10), B=c(5,6)),
      list(round=12, court=2, A=c(2,9),  B=c(3,8)),
      list(round=13, court=1, A=c(4,11), B=c(6,9)),
      list(round=13, court=2, A=c(5,10), B=c(7,8)),
      list(round=14, court=1, A=c(6,11), B=c(7,9)),
      list(round=14, court=2, A=c(1,4),  B=c(2,3))
    )
  } else if (n == 12) {
    specs <- list(
      list(round=1,  court=2, A=c(2,6),   B=c(3,5)),
      list(round=1,  court=3, A=c(9,11),  B=c(8,12)),
      list(round=2,  court=1, A=c(1,2),   B=c(5,10)),
      list(round=2,  court=2, A=c(3,12),  B=c(7,8)),
      list(round=2,  court=3, A=c(6,9),   B=c(4,11)),
      list(round=3,  court=1, A=c(1,6),   B=c(2,5)),
      list(round=3,  court=2, A=c(3,4),   B=c(8,11)),
      list(round=3,  court=3, A=c(7,12),  B=c(9,10)),
      list(round=4,  court=1, A=c(1,11),  B=c(4,8)),
      list(round=4,  court=2, A=c(2,10),  B=c(6,12)),
      list(round=4,  court=3, A=c(3,9),   B=c(5,7)),
      list(round=5,  court=1, A=c(1,9),   B=c(4,6)),
      list(round=5,  court=2, A=c(2,8),   B=c(3,7)),
      list(round=5,  court=3, A=c(5,11),  B=c(10,12)),
      list(round=6,  court=1, A=c(1,7),   B=c(3,11)),
      list(round=6,  court=2, A=c(2,12),  B=c(5,9)),
      list(round=6,  court=3, A=c(4,10),  B=c(6,8)),
      list(round=7,  court=2, A=c(1,3),   B=c(7,9)),
      list(round=7,  court=3, A=c(4,12),  B=c(6,10)),
      list(round=8,  court=1, A=c(1,10),  B=c(3,8)),
      list(round=8,  court=2, A=c(11,12), B=c(5,6)),
      list(round=8,  court=3, A=c(2,9),   B=c(4,7)),
      list(round=9,  court=1, A=c(1,12),  B=c(6,7)),
      list(round=9,  court=2, A=c(2,11),  B=c(3,10)),
      list(round=9,  court=3, A=c(5,8),   B=c(4,9)),
      list(round=10, court=1, A=c(1,8),   B=c(2,7)),
      list(round=10, court=2, A=c(4,5),   B=c(3,6)),
      list(round=10, court=3, A=c(9,12),  B=c(10,11)),
      list(round=11, court=1, A=c(1,4),   B=c(2,3)),
      list(round=11, court=2, A=c(5,12),  B=c(8,9)),
      list(round=11, court=3, A=c(7,10),  B=c(6,11)),
      list(round=12, court=2, A=c(1,5),   B=c(2,4)),
      list(round=12, court=3, A=c(7,11),  B=c(8,10))
    )
  } else {
    shiny::validate(shiny::need(FALSE, "This app currently supports ranked schedules for 4-12 players."))
  }
  
  games <- mk_games_df(p, specs)
  byes_tbl <- compute_byes_from_games(p, games)
  list(
    games = games %>% arrange(round, court, game_id),
    byes  = byes_tbl
  )
}

add_schedule_context <- function(schedule, phase, group, game_offset = 0, court_offset = 0) {
  games <- schedule$games %>%
    mutate(
      game_id = game_id + game_offset,
      court = court + court_offset,
      phase = phase,
      group = group,
      count_in_standings = count_in_standings %||% TRUE
    ) %>%
    select(game_id, phase, group, round, court, dplyr::everything())

  byes <- schedule$byes
  if (!is.null(byes)) {
    byes <- byes %>%
      mutate(phase = phase, group = group) %>%
      select(phase, group, round, byes)
  }

  list(games = games, byes = byes)
}

make_manual_game <- function(game_id, round_number, team_a, team_b, count_in_standings) {
  tibble(
    game_id = game_id,
    phase = "Manual",
    group = "Extra Games",
    round = round_number,
    court = 1L,
    A_idx = I(list(integer())),
    B_idx = I(list(integer())),
    teamA = paste(team_a, collapse = " / "),
    teamB = paste(team_b, collapse = " / "),
    teamA_display = paste(short_player_name(team_a), collapse = " / "),
    teamB_display = paste(short_player_name(team_b), collapse = " / "),
    count_in_standings = count_in_standings
  )
}

empty_manual_games <- function() {
  tibble(
    game_id = integer(),
    phase = character(),
    group = character(),
    round = integer(),
    court = integer(),
    A_idx = I(list()),
    B_idx = I(list()),
    teamA = character(),
    teamB = character(),
    teamA_display = character(),
    teamB_display = character(),
    count_in_standings = logical()
  )
}

bind_byes <- function(...) {
  byes <- bind_rows(...)
  if (nrow(byes) == 0 || !all(c("phase", "group", "round", "byes") %in% names(byes))) {
    return(NULL)
  }
  byes
}

snake_groups <- function(players) {
  n <- length(players)
  group_sizes <- c(floor(n / 2), ceiling(n / 2))
  groups <- list(character(), character())

  for (seed in seq_along(players)) {
    row <- ceiling(seed / 2)
    order <- if (row %% 2 == 1) c(1, 2) else c(2, 1)
    target_group <- if (seed %% 2 == 1) order[1] else order[2]

    if (length(groups[[target_group]]) >= group_sizes[target_group]) {
      target_group <- 3 - target_group
    }

    groups[[target_group]] <- c(groups[[target_group]], players[seed])
  }

  names(groups) <- c("Group A", "Group B")
  groups
}

snake_groups_n <- function(players, group_count) {
  n <- length(players)
  base_size <- n %/% group_count
  extras <- n %% group_count
  group_sizes <- rep(base_size, group_count)
  if (extras > 0) group_sizes[seq_len(extras)] <- group_sizes[seq_len(extras)] + 1L

  groups <- rep(list(character()), group_count)
  for (seed in seq_along(players)) {
    row <- ceiling(seed / group_count)
    row_order <- if (row %% 2 == 1) seq_len(group_count) else rev(seq_len(group_count))
    target_group <- row_order[((seed - 1L) %% group_count) + 1L]

    if (length(groups[[target_group]]) >= group_sizes[target_group]) {
      open_groups <- which(lengths(groups) < group_sizes)
      target_group <- open_groups[1]
    }

    groups[[target_group]] <- c(groups[[target_group]], players[seed])
  }

  names(groups) <- paste("Group", LETTERS[seq_len(group_count)])
  groups
}

make_two_group_prelim_schedule <- function(players) {
  groups <- snake_groups(players)
  parts <- list()
  game_offset <- 0

  for (idx in seq_along(groups)) {
    sch <- make_schedule(groups[[idx]])
    part <- add_schedule_context(
      sch,
      phase = "Preliminary",
      group = names(groups)[idx],
      game_offset = game_offset,
      court_offset = idx - 1
    )
    parts[[idx]] <- part
    game_offset <- max(part$games$game_id)
  }

  list(
    games = bind_rows(purrr::map(parts, "games")) %>% arrange(phase, round, court, game_id),
    byes = bind_byes(purrr::map(parts, "byes")),
    groups = groups
  )
}

make_multi_group_prelim_schedule <- function(players, group_count) {
  groups <- snake_groups_n(players, group_count)
  parts <- list()
  game_offset <- 0

  for (idx in seq_along(groups)) {
    sch <- make_schedule(groups[[idx]])
    part <- add_schedule_context(
      sch,
      phase = "Preliminary",
      group = names(groups)[idx],
      game_offset = game_offset,
      court_offset = idx - 1
    )
    parts[[idx]] <- part
    game_offset <- max(part$games$game_id)
  }

  list(
    games = bind_rows(purrr::map(parts, "games")) %>% arrange(phase, round, court, game_id),
    byes = bind_byes(purrr::map(parts, "byes")),
    groups = groups
  )
}

make_three_group_prelim_schedule <- function(players) {
  make_multi_group_prelim_schedule(players, 3)
}

make_four_group_prelim_schedule <- function(players) {
  make_multi_group_prelim_schedule(players, 4)
}

score_input_id <- function(prefix, gid, version) {
  paste0(prefix, "_", version, "_", gid)
}

scores_for_games <- function(games, input, version) {
  pull_val <- function(id) {
    v <- input[[id]]
    if (is.null(v)) NA_real_ else as.numeric(v)
  }

  tibble(
    game_id = games$game_id,
    scoreA = sapply(games$game_id, function(gid) pull_val(score_input_id("A", gid, version))),
    scoreB = sapply(games$game_id, function(gid) pull_val(score_input_id("B", gid, version)))
  )
}

games_complete <- function(scores_tbl) {
  nrow(scores_tbl) > 0 && all(!is.na(scores_tbl$scoreA) & !is.na(scores_tbl$scoreB))
}

played_scores <- function(scores_tbl) {
  scores_tbl %>%
    filter(!is.na(scoreA), !is.na(scoreB), !(scoreA == 0 & scoreB == 0))
}

played_games <- function(schedule_games, scores_tbl) {
  schedule_games %>%
    semi_join(played_scores(scores_tbl), by = "game_id")
}

canonical_team <- function(team) {
  str_split(team, " / ") %>%
    purrr::map_chr(~ paste(sort(str_trim(.x)), collapse = " / "))
}

canonical_matchup <- function(team_a, team_b) {
  team_a <- canonical_team(team_a)
  team_b <- canonical_team(team_b)
  purrr::map2_chr(team_a, team_b, ~ paste(sort(c(.x, .y)), collapse = " vs "))
}

empty_contested_matchups <- function() {
  tibble(
    `League Date` = as.Date(character()),
    matchup_key = character()
  )
}

contested_matchups_from_games <- function(schedule_games, league_date) {
  schedule_games %>%
    transmute(
      `League Date` = as.Date(league_date),
      matchup_key = canonical_matchup(teamA, teamB)
    ) %>%
    distinct()
}

players_in_games <- function(games, preferred_order = character()) {
  game_players <- unique(unlist(str_split(c(games$teamA, games$teamB), " / ")))
  game_players <- game_players[nzchar(game_players)]
  c(preferred_order[preferred_order %in% game_players], setdiff(game_players, preferred_order))
}

ranked_players_for_group <- function(players, games, scores_tbl) {
  compute_player_results(players, games, scores_tbl) %>% pull(Player)
}

compute_group_prelim_results <- function(prelim_schedule, prelim_scores) {
  group_names <- names(prelim_schedule$groups)
  bind_rows(purrr::map(group_names, function(group_name) {
    group_games <- prelim_schedule$games %>% filter(group == group_name)
    group_scores <- prelim_scores %>% semi_join(group_games, by = "game_id")
    compute_player_results(prelim_schedule$groups[[group_name]], group_games, group_scores) %>%
      mutate(Group = group_name) %>%
      select(Group, dplyr::everything())
  }))
}

make_two_group_finals_schedule <- function(prelim_schedule, prelim_scores, prelim_results = NULL) {
  if (!games_complete(prelim_scores)) return(NULL)

  group_names <- names(prelim_schedule$groups)
  if (is.null(prelim_results)) {
    rankings <- purrr::map(group_names, function(group_name) {
      group_games <- prelim_schedule$games %>% filter(group == group_name)
      group_scores <- prelim_scores %>% semi_join(group_games, by = "game_id")
      ranked_players_for_group(prelim_schedule$groups[[group_name]], group_games, group_scores)
    })
  } else {
    rankings <- purrr::map(group_names, function(group_name) {
      prelim_results %>% filter(Group == group_name) %>% pull(Player)
    })
  }
  names(rankings) <- group_names

  championship_players <- c(rankings[[1]][1], rankings[[2]][1], rankings[[1]][2], rankings[[2]][2])
  consolation_players <- character()
  max_rank <- max(length(rankings[[1]]), length(rankings[[2]]))
  for (rank in seq(3, max_rank)) {
    if (rank <= length(rankings[[1]])) consolation_players <- c(consolation_players, rankings[[1]][rank])
    if (rank <= length(rankings[[2]])) consolation_players <- c(consolation_players, rankings[[2]][rank])
  }

  game_offset <- max(prelim_schedule$games$game_id)
  championship <- add_schedule_context(
    make_schedule(championship_players),
    phase = "Finals",
    group = "Championship Final",
    game_offset = game_offset,
    court_offset = 0
  )

  consolation <- add_schedule_context(
    make_schedule(consolation_players),
    phase = "Finals",
    group = "Consolation Final",
    game_offset = max(championship$games$game_id),
    court_offset = 1
  )

  list(
    games = bind_rows(championship$games, consolation$games) %>% arrange(phase, round, court, game_id),
    byes = bind_byes(championship$byes, consolation$byes),
    championship_players = championship_players,
    consolation_players = consolation_players
  )
}

make_three_group_finals_schedule <- function(prelim_schedule, prelim_scores, prelim_results = NULL) {
  if (!games_complete(prelim_scores)) return(NULL)

  if (is.null(prelim_results)) {
    prelim_results <- compute_group_prelim_results(prelim_schedule, prelim_scores)
  }

  ranked <- prelim_results %>%
    mutate(.rank_num = suppressWarnings(as.integer(Rank))) %>%
    filter(!is.na(.rank_num))

  group_winners <- ranked %>%
    filter(.rank_num == 1L) %>%
    arrange(Group) %>%
    pull(Player)

  wildcard <- ranked %>%
    filter(.rank_num > 1L) %>%
    arrange(.rank_num, desc(`Win %`), desc(Total), Player) %>%
    slice_head(n = 1) %>%
    pull(Player)

  championship_players <- c(group_winners, wildcard)
  if (length(championship_players) != 4 || any(!nzchar(championship_players))) {
    return(NULL)
  }

  championship <- add_schedule_context(
    make_schedule(championship_players),
    phase = "Finals",
    group = "Championship Final",
    game_offset = max(prelim_schedule$games$game_id),
    court_offset = 0
  )

  list(
    games = championship$games %>% arrange(phase, round, court, game_id),
    byes = championship$byes,
    championship_players = championship_players
  )
}

make_four_group_finals_schedule <- function(prelim_schedule, prelim_scores, prelim_results = NULL) {
  if (!games_complete(prelim_scores)) return(NULL)

  if (is.null(prelim_results)) {
    prelim_results <- compute_group_prelim_results(prelim_schedule, prelim_scores)
  }

  championship_players <- prelim_results %>%
    mutate(.rank_num = suppressWarnings(as.integer(Rank))) %>%
    filter(.rank_num == 1L) %>%
    arrange(Group) %>%
    pull(Player)

  if (length(championship_players) != 4 || any(!nzchar(championship_players))) {
    return(NULL)
  }

  championship <- add_schedule_context(
    make_schedule(championship_players),
    phase = "Finals",
    group = "Championship Final",
    game_offset = max(prelim_schedule$games$game_id),
    court_offset = 0
  )

  list(
    games = championship$games %>% arrange(phase, round, court, game_id),
    byes = championship$byes,
    championship_players = championship_players
  )
}

offset_numeric_ranks <- function(tbl, offset) {
  tbl %>%
    mutate(
      Rank = case_when(
        Rank == "Shootout" ~ Rank,
        TRUE ~ as.character(suppressWarnings(as.integer(Rank)) + offset)
      )
    )
}

compute_two_group_results <- function(prelim_schedule, prelim_scores, finals_schedule, all_scores) {
  if (is.null(finals_schedule)) {
    group_names <- names(prelim_schedule$groups)
    return(bind_rows(purrr::map(group_names, function(group_name) {
      group_games <- prelim_schedule$games %>% filter(group == group_name)
      group_scores <- prelim_scores %>% semi_join(group_games, by = "game_id")
      compute_player_results(prelim_schedule$groups[[group_name]], group_games, group_scores) %>%
        mutate(Group = group_name) %>%
        select(Group, dplyr::everything())
    })))
  }

  championship_games <- finals_schedule$games %>% filter(group == "Championship Final")
  championship_scores <- all_scores %>% semi_join(championship_games, by = "game_id")
  consolation_games <- finals_schedule$games %>% filter(group == "Consolation Final")
  consolation_scores <- all_scores %>% semi_join(consolation_games, by = "game_id")

  championship <- compute_player_results(
    finals_schedule$championship_players,
    championship_games,
    championship_scores
  ) %>%
    mutate(Group = "Championship Final") %>%
    select(Group, dplyr::everything())

  consolation <- compute_player_results(
    finals_schedule$consolation_players,
    consolation_games,
    consolation_scores
  ) %>%
    offset_numeric_ranks(4) %>%
    mutate(Group = "Consolation Final") %>%
    select(Group, dplyr::everything())

  bind_rows(championship, consolation)
}

find_shootout_groups <- function(results_tbl) {
  if (!"Rank" %in% names(results_tbl) || !"Player" %in% names(results_tbl)) return(list())

  group_cols <- intersect(c("Group", "Wins", "Losses", "Win %", "Total"), names(results_tbl))
  groups_tbl <- results_tbl %>%
    mutate(
      .row_id = row_number(),
      .seed = if ("Seed" %in% names(.)) Seed else row_number()
    ) %>%
    filter(Rank == "Shootout") %>%
    group_by(across(all_of(group_cols))) %>%
    filter(n() >= 2) %>%
    summarise(
      rows = list(.row_id),
      players = list(Player),
      seeds = list(.seed),
      .groups = "drop"
    )

  if (nrow(groups_tbl) == 0) return(list())

  groups_tbl %>%
    mutate(
      label = if ("Group" %in% names(.)) {
        paste0(Group, " | ", Wins, " wins | ", Total, " point diff")
      } else {
        paste0(Wins, " wins | ", Total, " point diff")
      },
      id = paste0("shootout_", str_replace_all(str_to_lower(label), "[^a-z0-9]+", "_"), row_number())
    ) %>%
    split(seq_len(nrow(.)))
}

apply_shootout_resolutions <- function(results_tbl, shootout_groups, input) {
  if (length(shootout_groups) == 0) return(results_tbl)

  out <- results_tbl
  for (group_info in shootout_groups) {
    rows <- unlist(group_info$rows)
    players <- unlist(group_info$players)
    seeds <- unlist(group_info$seeds)
    players <- players[order(seeds)]

    if (length(players) == 3) {
      top_seed <- players[1]
      lower_seeds <- players[2:3]
      first_winner <- input[[paste0(group_info$id, "_first_winner")]]
      final_winner <- input[[paste0(group_info$id, "_final_winner")]]
      if (is.null(first_winner) || is.null(final_winner) ||
          !nzchar(first_winner) || !nzchar(final_winner) ||
          !(first_winner %in% lower_seeds) ||
          !(final_winner %in% c(top_seed, first_winner))) {
        next
      }
      first_loser <- setdiff(lower_seeds, first_winner)
      final_loser <- setdiff(c(top_seed, first_winner), final_winner)
      resolved_players <- c(final_winner, final_loser, first_loser)
    } else {
      winner <- input[[paste0(group_info$id, "_winner")]]
      loser <- input[[paste0(group_info$id, "_loser")]]
      if (is.null(winner) || is.null(loser) || !nzchar(winner) || !nzchar(loser) || winner == loser) {
        next
      }

      middle <- players[!(players %in% c(winner, loser))]
      resolved_players <- c(winner, middle, loser)
    }

    out[rows, ] <- out[match(resolved_players, out$Player), ]
    if ("Group" %in% names(out)) {
      group_name <- out$Group[rows[1]]
      group_rows <- which(out$Group == group_name)
      start_rank <- match(min(rows), group_rows)
    } else {
      start_rank <- min(rows)
    }
    out$Rank[rows] <- as.character(seq(start_rank, start_rank + length(rows) - 1))
  }

  out
}

unresolved_shootout_labels <- function(shootout_groups, input) {
  purrr::keep(shootout_groups, function(group_info) {
    players <- unlist(group_info$players)
    seeds <- unlist(group_info$seeds)
    players <- players[order(seeds)]

    if (length(players) == 3) {
      top_seed <- players[1]
      lower_seeds <- players[2:3]
      first_winner <- input[[paste0(group_info$id, "_first_winner")]]
      final_winner <- input[[paste0(group_info$id, "_final_winner")]]
      return(
        is.null(first_winner) || is.null(final_winner) ||
          !nzchar(first_winner) || !nzchar(final_winner) ||
          !(first_winner %in% lower_seeds) ||
          !(final_winner %in% c(top_seed, first_winner))
      )
    }

    winner <- input[[paste0(group_info$id, "_winner")]]
    loser <- input[[paste0(group_info$id, "_loser")]]
    is.null(winner) || is.null(loser) || !nzchar(winner) || !nzchar(loser) || winner == loser
  }) %>%
    purrr::map_chr("label")
}

# ---------- Scoring / Spreadsheet (by ROUND) ----------------------------------

player_game_results <- function(schedule_games, scores_tbl) {
  schedule_games %>%
    mutate(A_players = str_split(teamA, " / "),
           B_players = str_split(teamB, " / ")) %>%
    select(game_id, round, court, A_players, B_players) %>%
    pivot_longer(cols = c(A_players, B_players),
                 names_to = "team_label", values_to = "players") %>%
    mutate(team_label = ifelse(team_label == "A_players", "A", "B")) %>%
    unnest(players) %>%
    rename(player = players) %>%
    left_join(scores_tbl, by = "game_id") %>%
    mutate(
      diff = ifelse(is.na(scoreA) | is.na(scoreB), NA_real_, scoreA - scoreB),
      pdiff = case_when(
        is.na(diff) ~ NA_real_,
        team_label == "A" ~ diff,
        TRUE ~ -diff
      ),
      result = case_when(
        is.na(diff) ~ NA_character_,
        team_label == "A" & diff > 0 ~ "W",
        team_label == "B" & diff < 0 ~ "W",
        diff == 0 ~ "T",
        TRUE ~ "L"
      )
    )
}

compute_player_results <- function(players, schedule_games, scores_tbl) {
  game_results <- player_game_results(schedule_games, scores_tbl)
  round_cols_order <- paste0("Round ", sort(unique(schedule_games$round)))
  base <- tibble(Player = players, Seed = seq_along(players))

  records <- game_results %>%
    group_by(player) %>%
    summarise(
      Wins = sum(result == "W", na.rm = TRUE),
      Losses = sum(result == "L", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      `Win %` = if_else(Wins + Losses > 0, Wins / (Wins + Losses), NA_real_)
    )

  rdiffs <- game_results %>%
    group_by(player, round) %>%
    summarise(
      rdiff = if (all(is.na(pdiff))) NA_real_ else sum(pdiff, na.rm = TRUE),
      .groups = "drop"
    )

  round_wide <- rdiffs %>%
    mutate(col = paste0("Round ", round)) %>%
    select(player, col, rdiff) %>%
    pivot_wider(names_from = col, values_from = rdiff)

  for (rc in setdiff(round_cols_order, names(round_wide))) round_wide[[rc]] <- NA_real_

  round_wide <- round_wide %>%
    select(player, all_of(round_cols_order))
  round_wide$Total <- rowSums(
    replace(round_wide[round_cols_order], is.na(round_wide[round_cols_order]), 0),
    na.rm = TRUE
  )

  tbl <- base %>%
    left_join(records, by = c("Player" = "player")) %>%
    left_join(round_wide, by = c("Player" = "player")) %>%
    mutate(
      Player = short_player_name(Player),
      Wins = replace_na(Wins, 0L),
      Losses = replace_na(Losses, 0L)
    ) %>%
    select(Player, Seed, Wins, Losses, `Win %`, all_of(round_cols_order), Total)

  add_final_ranking(tbl)
}

add_final_ranking <- function(tbl) {
  ranked <- tbl %>%
    mutate(
      .win = replace_na(`Win %`, -1),
      .tot = replace_na(Total, -Inf)
    ) %>%
    arrange(desc(.win), desc(.tot), Player) %>%
    mutate(.pos = row_number())

  tie_info <- ranked %>%
    group_by(.win, .tot) %>%
    summarise(.start_pos = min(.pos), .n = n(), .groups = "drop")

  ranked %>%
    left_join(tie_info, by = c(".win", ".tot")) %>%
    mutate(
      Rank = if_else(.n > 1L, "Shootout", as.character(.start_pos))
    ) %>%
    select(Rank, Player, Seed, Wins, Losses, `Win %`, dplyr::everything(), -`.win`, -`.tot`, -`.pos`, -`.start_pos`, -`.n`)
}

extract_sheet_id <- function(url_or_id) {
  if (is.null(url_or_id) || !nzchar(trimws(url_or_id))) {
    env_id <- Sys.getenv("GOOGLE_SHEET_ID", "")
    if (nzchar(env_id)) return(env_id)
    stop("Enter a Google Sheet URL, or set GOOGLE_SHEET_ID in your environment.")
  }

  x <- trimws(url_or_id)
  if (!grepl("^https?://", x)) return(x)

  id <- stringr::str_match(x, "/d/([a-zA-Z0-9-_]+)")[, 2]
  if (!is.na(id)) return(id)

  id <- stringr::str_match(x, "[?&]id=([a-zA-Z0-9-_]+)")[, 2]
  if (!is.na(id)) return(id)

  stop("Could not parse a Google Sheet ID from that URL.")
}

google_sheet_url <- function(url_or_id) {
  sheet_id <- extract_sheet_id(url_or_id)
  paste0("https://docs.google.com/spreadsheets/d/", sheet_id, "/edit")
}

format_mode_value <- function(mode) {
  if (mode %in% c("two_group", "three_group")) "group_final" else mode %||% "single"
}

group_final_type <- function(players) {
  n <- length(players)
  if (n >= 16) "four_group" else if (n >= 12) "three_group" else "two_group"
}

season_raw_columns <- c("League Date", "Player", "Win", "Losses", "Games", "W-L %", "PD")
daily_raw_columns <- c("League Date", "Set ID", "Player", "Win", "Losses", "Games", "W-L %", "PD")
game_raw_columns <- c(
  "League Date", "Set ID", "Game ID", "Phase", "Group", "Round", "Court",
  "Team A Player 1", "Team A Player 2", "Team B Player 1", "Team B Player 2",
  "Team A Score", "Team B Score", "Counts in Standings"
)

empty_season_raw_results <- function() {
  tibble(
    `League Date` = as.Date(character()),
    Player = character(),
    Win = integer(),
    Losses = integer(),
    Games = integer(),
    `W-L %` = numeric(),
    PD = numeric()
  )
}

empty_daily_raw_results <- function() {
  tibble(
    `League Date` = as.Date(character()),
    `Set ID` = character(),
    Player = character(),
    Win = integer(),
    Losses = integer(),
    Games = integer(),
    `W-L %` = numeric(),
    PD = numeric()
  )
}

empty_game_raw_results <- function() {
  tibble(
    `League Date` = as.Date(character()),
    `Set ID` = character(),
    `Game ID` = integer(),
    Phase = character(),
    Group = character(),
    Round = integer(),
    Court = integer(),
    `Team A Player 1` = character(),
    `Team A Player 2` = character(),
    `Team B Player 1` = character(),
    `Team B Player 2` = character(),
    `Team A Score` = numeric(),
    `Team B Score` = numeric(),
    `Counts in Standings` = logical()
  )
}

game_results_for_history <- function(schedule_games, scores_tbl, league_date, set_id) {
  team_player <- function(team, position) {
    purrr::map_chr(str_split(team, " / ", n = 2), ~ .x[position] %||% NA_character_)
  }

  schedule_games %>%
    inner_join(played_scores(scores_tbl), by = "game_id") %>%
    transmute(
      `League Date` = as.Date(league_date),
      `Set ID` = as.character(set_id),
      `Game ID` = as.integer(game_id),
      Phase = as.character(phase),
      Group = as.character(group),
      Round = as.integer(round),
      Court = as.integer(court),
      `Team A Player 1` = team_player(teamA, 1),
      `Team A Player 2` = team_player(teamA, 2),
      `Team B Player 1` = team_player(teamB, 1),
      `Team B Player 2` = team_player(teamB, 2),
      `Team A Score` = as.numeric(scoreA),
      `Team B Score` = as.numeric(scoreB),
      `Counts in Standings` = as.logical(count_in_standings)
    )
}

read_game_raw_results <- function(sheet_id, sheet_name = "Game Raw Results") {
  if (!(sheet_name %in% sheet_names(sheet_id))) return(empty_game_raw_results())

  existing <- read_sheet(ss = sheet_id, sheet = sheet_name, col_types = "c")

  if (nrow(existing) == 0) return(empty_game_raw_results())

  for (col in setdiff(game_raw_columns, names(existing))) {
    existing[[col]] <- NA
  }

  existing %>%
    select(any_of(game_raw_columns)) %>%
    mutate(
      `League Date` = as.Date(`League Date`),
      `Set ID` = as.character(`Set ID`),
      `Game ID` = as.integer(`Game ID`),
      Round = as.integer(Round),
      Court = as.integer(Court),
      `Team A Score` = as.numeric(`Team A Score`),
      `Team B Score` = as.numeric(`Team B Score`),
      `Counts in Standings` = toupper(as.character(`Counts in Standings`)) == "TRUE"
    )
}

update_game_raw_results <- function(existing_raw, set_raw, league_date, set_id) {
  replaced_game_ids <- set_raw$`Game ID`

  bind_rows(
    existing_raw %>%
      filter(!(
        as.Date(`League Date`) == as.Date(league_date) &
          `Set ID` == set_id &
          `Game ID` %in% replaced_game_ids
      )),
    set_raw
  ) %>%
    arrange(`League Date`, `Set ID`, Round, Court, `Game ID`)
}

compute_results_from_game_raw <- function(game_raw) {
  counted_games <- game_raw %>%
    filter(
      `Counts in Standings`,
      !is.na(`Team A Score`),
      !is.na(`Team B Score`)
    )

  if (nrow(counted_games) == 0) {
    return(tibble(
      Rank = integer(),
      Player = character(),
      Wins = integer(),
      Losses = integer(),
      `Win %` = numeric(),
      Total = numeric()
    ))
  }

  team_rows <- bind_rows(
    counted_games %>%
      transmute(
        player1 = `Team A Player 1`,
        player2 = `Team A Player 2`,
        win = as.integer(`Team A Score` > `Team B Score`),
        loss = as.integer(`Team A Score` < `Team B Score`),
        point_diff = `Team A Score` - `Team B Score`
      ),
    counted_games %>%
      transmute(
        player1 = `Team B Player 1`,
        player2 = `Team B Player 2`,
        win = as.integer(`Team B Score` > `Team A Score`),
        loss = as.integer(`Team B Score` < `Team A Score`),
        point_diff = `Team B Score` - `Team A Score`
      )
  )

  bind_rows(
    team_rows %>% transmute(Player = player1, win, loss, point_diff),
    team_rows %>% transmute(Player = player2, win, loss, point_diff)
  ) %>%
    filter(!is.na(Player), nzchar(Player)) %>%
    group_by(Player) %>%
    summarise(
      Wins = sum(win),
      Losses = sum(loss),
      `Win %` = if_else(Wins + Losses > 0, Wins / (Wins + Losses), 0),
      Total = sum(point_diff),
      .groups = "drop"
    ) %>%
    arrange(desc(Wins), desc(`Win %`), desc(Total), Player) %>%
    mutate(Rank = row_number(), .before = Player)
}

compute_elo_ratings <- function(game_raw, initial_rating = 1500, k_factor = 32) {
  player_columns <- c(
    "Team A Player 1", "Team A Player 2", "Team B Player 1", "Team B Player 2"
  )
  rated_games <- game_raw %>%
    filter(
      `Counts in Standings`,
      !is.na(`Team A Score`),
      !is.na(`Team B Score`),
      if_all(all_of(player_columns), ~ !is.na(.x) & nzchar(.x))
    ) %>%
    arrange(`League Date`, `Set ID`, Round, Court, `Game ID`)

  if (nrow(rated_games) == 0) {
    return(tibble(
      Rank = integer(),
      Player = character(),
      Elo = numeric(),
      Games = integer(),
      Wins = integer(),
      Losses = integer(),
      Ties = integer(),
      `Strength of Schedule` = numeric()
    ))
  }

  players <- unique(unlist(rated_games[player_columns], use.names = FALSE))
  players <- players[!is.na(players) & nzchar(players)]
  ratings <- stats::setNames(rep(initial_rating, length(players)), players)
  games <- stats::setNames(integer(length(players)), players)
  wins <- stats::setNames(integer(length(players)), players)
  losses <- stats::setNames(integer(length(players)), players)
  ties <- stats::setNames(integer(length(players)), players)

  for (game_idx in seq_len(nrow(rated_games))) {
    game <- rated_games[game_idx, ]
    team_a <- c(game$`Team A Player 1`, game$`Team A Player 2`)
    team_b <- c(game$`Team B Player 1`, game$`Team B Player 2`)
    # A doubles team's Elo is the mean of its two player ratings. Both players
    # receive the full team adjustment, keeping the four-player pool zero-sum.
    team_a_rating <- mean(ratings[team_a])
    team_b_rating <- mean(ratings[team_b])
    expected_a <- 1 / (1 + 10 ^ ((team_b_rating - team_a_rating) / 400))
    actual_a <- if (game$`Team A Score` > game$`Team B Score`) {
      1
    } else if (game$`Team A Score` < game$`Team B Score`) {
      0
    } else {
      0.5
    }
    rating_change <- k_factor * (actual_a - expected_a)

    ratings[team_a] <- ratings[team_a] + rating_change
    ratings[team_b] <- ratings[team_b] - rating_change
    games[c(team_a, team_b)] <- games[c(team_a, team_b)] + 1L

    if (actual_a == 1) {
      wins[team_a] <- wins[team_a] + 1L
      losses[team_b] <- losses[team_b] + 1L
    } else if (actual_a == 0) {
      wins[team_b] <- wins[team_b] + 1L
      losses[team_a] <- losses[team_a] + 1L
    } else {
      ties[c(team_a, team_b)] <- ties[c(team_a, team_b)] + 1L
    }
  }

  # SOS is the average final Elo of the opposing team in each rated game.
  sos_total <- stats::setNames(numeric(length(players)), players)
  sos_games <- stats::setNames(integer(length(players)), players)
  for (game_idx in seq_len(nrow(rated_games))) {
    game <- rated_games[game_idx, ]
    team_a <- c(game$`Team A Player 1`, game$`Team A Player 2`)
    team_b <- c(game$`Team B Player 1`, game$`Team B Player 2`)
    sos_total[team_a] <- sos_total[team_a] + mean(ratings[team_b])
    sos_total[team_b] <- sos_total[team_b] + mean(ratings[team_a])
    sos_games[c(team_a, team_b)] <- sos_games[c(team_a, team_b)] + 1L
  }

  tibble(
    Player = players,
    Elo = round(unname(ratings[players]), 1),
    Games = unname(games[players]),
    Wins = unname(wins[players]),
    Losses = unname(losses[players]),
    Ties = unname(ties[players]),
    `Strength of Schedule` = round(unname(sos_total[players] / sos_games[players]), 1)
  ) %>%
    arrange(desc(Elo), desc(`Strength of Schedule`), Player) %>%
    mutate(Rank = min_rank(desc(Elo)), .before = Player)
}

daily_results_for_season <- function(results_tbl, league_date) {
  results_tbl %>%
    transmute(
      `League Date` = as.Date(league_date),
      Player,
      Win = Wins,
      Losses,
      Games = Wins + Losses,
      `W-L %` = `Win %`,
      PD = Total
    )
}

daily_set_results <- function(results_tbl, league_date, set_id) {
  daily_results_for_season(results_tbl, league_date) %>%
    mutate(`Set ID` = set_id, .after = `League Date`)
}

read_daily_raw_results <- function(sheet_id, sheet_name = "Daily Raw Results") {
  existing <- tryCatch(
    read_sheet(ss = sheet_id, sheet = sheet_name, col_types = "c"),
    error = function(e) empty_daily_raw_results()
  )

  if (nrow(existing) == 0) return(empty_daily_raw_results())

  for (col in setdiff(daily_raw_columns, names(existing))) {
    existing[[col]] <- NA
  }

  existing %>%
    select(any_of(daily_raw_columns)) %>%
    mutate(
      `League Date` = as.Date(`League Date`),
      `Set ID` = as.character(`Set ID`),
      Win = as.integer(Win),
      Losses = as.integer(Losses),
      Games = as.integer(Games),
      `W-L %` = as.numeric(`W-L %`),
      PD = as.numeric(PD)
    )
}

update_daily_raw_results <- function(existing_raw, set_raw, league_date, set_id) {
  bind_rows(
    existing_raw %>%
      filter(!(as.Date(`League Date`) == as.Date(league_date) & `Set ID` == set_id)),
    set_raw
  ) %>%
    arrange(`League Date`, `Set ID`, Player)
}

compute_daily_results <- function(daily_raw, league_date) {
  day_rows <- daily_raw %>%
    filter(as.Date(`League Date`) == as.Date(league_date))

  if (nrow(day_rows) == 0) {
    return(tibble(
      Rank = character(),
      Player = character(),
      Wins = integer(),
      Losses = integer(),
      `Win %` = numeric(),
      Total = numeric()
    ))
  }

  day_rows %>%
    group_by(Player) %>%
    summarise(
      Wins = sum(Win, na.rm = TRUE),
      Losses = sum(Losses, na.rm = TRUE),
      Total = sum(PD, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(Player) %>%
    mutate(
      Seed = row_number(),
      `Win %` = if_else(Wins + Losses > 0, Wins / (Wins + Losses), NA_real_)
    ) %>%
    select(Player, Seed, Wins, Losses, `Win %`, Total) %>%
    add_final_ranking() %>%
    select(-any_of("Seed"))
}

read_season_raw_results <- function(sheet_id, sheet_name = "Season Raw Results") {
  existing <- tryCatch(
    read_sheet(ss = sheet_id, sheet = sheet_name, col_types = "c"),
    error = function(e) empty_season_raw_results()
  )

  if (nrow(existing) == 0) return(empty_season_raw_results())

  for (col in setdiff(season_raw_columns, names(existing))) {
    existing[[col]] <- NA
  }

  existing %>%
    select(any_of(season_raw_columns)) %>%
    mutate(
      `League Date` = as.Date(`League Date`),
      Win = as.integer(Win),
      Losses = as.integer(Losses),
      Games = as.integer(Games),
      `W-L %` = as.numeric(`W-L %`),
      PD = as.numeric(PD)
    )
}

update_season_raw_results <- function(existing_raw, daily_raw, league_date) {
  bind_rows(
    existing_raw %>% filter(as.Date(`League Date`) != as.Date(league_date)),
    daily_raw
  ) %>%
    arrange(`League Date`, Player)
}

compute_season_standings <- function(season_raw) {
  if (nrow(season_raw) == 0) {
    return(tibble(
      Player = character(),
      Win = integer(),
      Losses = integer(),
      Games = integer(),
      `W-L %` = numeric(),
      `Rank 1` = integer(),
      PD = numeric(),
      `PD/Game` = numeric(),
      `Rank 2` = integer(),
      `Avg Rank` = numeric()
    ))
  }

  season_raw %>%
    group_by(Player) %>%
    summarise(
      Win = sum(Win, na.rm = TRUE),
      Losses = sum(Losses, na.rm = TRUE),
      Games = sum(Games, na.rm = TRUE),
      PD = sum(PD, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      `W-L %` = if_else(Games > 0, Win / Games, NA_real_),
      `PD/Game` = if_else(Games > 0, PD / Games, NA_real_),
      `Rank 1` = min_rank(desc(`W-L %`)),
      `Rank 2` = min_rank(desc(`PD/Game`)),
      `Avg Rank` = (`Rank 1` + `Rank 2`) / 2
    ) %>%
    select(Player, Win, Losses, Games, `W-L %`, `Rank 1`, PD, `PD/Game`, `Rank 2`, `Avg Rank`) %>%
    arrange(`Avg Rank`, desc(`W-L %`), `Rank 1`, `Rank 2`, desc(`PD/Game`), Player)
}

read_players_from_season_standings <- function(sheet_id, sheet_name = "Season Standings") {
  standings <- read_sheet(ss = sheet_id, sheet = sheet_name, col_types = "c")
  if (!"Player" %in% names(standings)) {
    stop("Season Standings does not include a Player column.", call. = FALSE)
  }

  players <- standings$Player %>%
    str_trim()
  players <- players[nzchar(players)]

  if (length(players) == 0) {
    stop("Season Standings has no players yet.", call. = FALSE)
  }

  players
}

gs_auth <- function() {
  sa <- Sys.getenv("GOOGLE_SERVICE_ACCOUNT_JSON", "")
  if (!nzchar(sa)) {
    sa <- "secrets/game-scheduler-service-account.json"
  }

  gs4_deauth()

  if (file.exists(sa)) {
    gs4_auth(path = sa, cache = FALSE)
    return(invisible(TRUE))
  }

  if (grepl("^\\s*\\{", sa)) {
    creds <- jsonlite::fromJSON(sa, simplifyVector = FALSE)
    gs4_auth(
      credentials = gargle::credentials_service_account(info = creds),
      cache = FALSE
    )
    return(invisible(TRUE))
  }

  if (interactive()) {
    gs4_auth(email = TRUE)
    return(invisible(TRUE))
  }

  stop(
    "Google Sheets credentials are not configured on the server. ",
    "Add secrets/game-scheduler-service-account.json and a project .Renviron, then redeploy.",
    call. = FALSE
  )
}

push_results_to_sheet <- function(results_tbl, sheet_id, sheet_name = "DDC Results") {
  gs_auth()
  sheet_write(results_tbl, ss = sheet_id, sheet = sheet_name)
  format_results_sheet(sheet_id, sheet_name, results_tbl)
  props <- sheet_properties(sheet_id)
  gid <- props$sheet_id[props$name == sheet_name]
  if (length(gid) == 1 && !is.na(gid)) {
    paste0("https://docs.google.com/spreadsheets/d/", sheet_id, "/edit#gid=", gid)
  } else {
    paste0("https://docs.google.com/spreadsheets/d/", sheet_id, "/edit")
  }
}

push_result_tabs_to_sheet <- function(tabs, sheet_id, format_sheets = names(tabs)) {
  gs_auth()
  purrr::iwalk(tabs, function(tbl, sheet_name) {
    sheet_write(tbl, ss = sheet_id, sheet = sheet_name)
    if (sheet_name %in% format_sheets) {
      format_results_sheet(sheet_id, sheet_name, tbl)
    }
  })
  paste0("https://docs.google.com/spreadsheets/d/", sheet_id, "/edit")
}

format_results_sheet <- function(sheet_id, sheet_name, results_tbl) {
  col_letter <- function(idx) {
    letters <- character()
    while (idx > 0) {
      rem <- (idx - 1L) %% 26L
      letters <- c(LETTERS[rem + 1L], letters)
      idx <- (idx - rem - 1L) %/% 26L
    }
    paste0(letters, collapse = "")
  }

  col_range <- function(col_name) {
    letter <- col_letter(match(col_name, names(results_tbl)))
    paste0(letter, ":", letter)
  }

  apply_format <- function(range, ...) {
    cell <- googlesheets4:::CellData(
      userEnteredFormat = do.call(
        googlesheets4:::new,
        c(list("CellFormat"), list(...))
      )
    )
    range_flood(sheet_id, sheet = sheet_name, range = range, cell = cell)
  }

  apply_format(
    "1:1",
    horizontalAlignment = "CENTER",
    textFormat = list(bold = TRUE)
  )

  text_cols <- intersect(c("Group", "Player"), names(results_tbl))
  for (col in text_cols) {
    apply_format(
      col_range(col),
      horizontalAlignment = "LEFT"
    )
  }

  centered_cols <- setdiff(names(results_tbl), text_cols)
  for (col in centered_cols) {
    apply_format(
      col_range(col),
      horizontalAlignment = "CENTER"
    )
  }

  percent_cols <- intersect(c("Win %", "W-L %"), names(results_tbl))
  for (col in percent_cols) {
    apply_format(
      col_range(col),
      horizontalAlignment = "CENTER",
      numberFormat = list(type = "PERCENT", pattern = "0.00%")
    )
  }

  decimal_cols <- intersect(c("PD/Game", "Avg Rank"), names(results_tbl))
  for (col in decimal_cols) {
    apply_format(
      col_range(col),
      horizontalAlignment = "CENTER",
      numberFormat = list(type = "NUMBER", pattern = "0.00")
    )
  }

  numeric_cols <- setdiff(
    names(results_tbl)[vapply(results_tbl, is.numeric, logical(1))],
    c(percent_cols, decimal_cols)
  )
  for (col in numeric_cols) {
    apply_format(
      col_range(col),
      horizontalAlignment = "CENTER",
      numberFormat = list(type = "NUMBER", pattern = "0")
    )
  }

  range_autofit(sheet_id, sheet = sheet_name, dimension = "columns")
  invisible(TRUE)
}

# ---------- UI ----------------------------------------------------------------

ui <- fluidPage(
  useShinyjs(),
  tags$head(tags$style(HTML("
    .small-input input { max-width: 90px; }
    .score-box { display: inline-block; margin-right: 8px; }
    .round-header { background:#f6f6f6; padding:6px 10px; margin-top:10px; border-radius:6px; }
    .bye-line { font-style: italic; margin-left:0; margin-top:4px; }
    .btn-muted-red { background:#b85c5c; border-color:#a24f4f; color:#fff; }
    .btn-muted-red:hover, .btn-muted-red:focus { background:#a24f4f; border-color:#8f4545; color:#fff; }
    .btn-muted-red[disabled] { background:#c98a8a; border-color:#bb7777; color:#fff; opacity:0.65; }
  "))),
  # JS: heartbeat + LocalStorage save/restore
  tags$script(HTML("
    // Keep-alive: ping server every 25s
    setInterval(function(){ Shiny.setInputValue('keepalive', Math.random(), {priority:'event'}); }, 25000);

    // Save state sent from server
    Shiny.addCustomMessageHandler('saveState', function(state){
      try { localStorage.setItem('ddc_sched_state_v2', JSON.stringify(state)); } catch(e) {}
    });

    // Server asks for saved state
    Shiny.addCustomMessageHandler('requestState', function(x){
      var raw = localStorage.getItem('ddc_sched_state_v2');
      Shiny.setInputValue('saved_state', raw || null, {priority:'event'});
    });
  ")),
  titlePanel("DDC / Escape!! - Ranked Pairings & Scores (4-19 players)"),
  tags$p(
    class = "text-muted",
    "MoC Ranked Pairings are based on the Kodiak system developed by Cade Loving."
  ),
  
  sidebarLayout(
    sidebarPanel(
      h4("Enter players in seeded order (one per line)"),
      textAreaInput("players_raw", NULL,
                    placeholder = "Jim\nHank\nScott\nDrew\n…", rows = 10),
      actionButton("load_standings_players", "Load From Standings", class = "btn-default"),
      helpText("Loads current season order into the editable player list."),
      radioButtons(
        "format_mode",
        "Format",
        choices = c(
          "MoC (4-12 players)" = "single",
          "Groups + Finals (8-19 players)" = "group_final"
        ),
        selected = "single"
      ),
      actionButton("make_schedule", "Generate Schedule", class = "btn-primary"),
      uiOutput("finals_controls"),
      br(), br(),
      hr(),
      h4("Scorekeeper"),
      passwordInput("admin_password", "Admin password"),
      actionButton("unlock_admin", "Unlock scorekeeping", class = "btn-warning"),
      uiOutput("admin_status"),
      uiOutput("manual_game_button_ui"),
      hr(),
      h4("Results"),
      dateInput("league_date", "League date", value = Sys.Date()),
      uiOutput("check_results_ui"),
      actionButton("push_sheets", "Push Results", class = "btn-success"),
      actionButton("finalize_day", "Finalize Day", class = "btn-primary"),
      helpText(
        tags$strong("To push to your own Google Sheet:"),
        tags$ol(
          tags$li("Create a sheet and paste its URL above."),
          tags$li(
            "Share the sheet with ",
            tags$code(google_service_account_email()),
            " as Editor (you can uncheck \"Notify people\")."
          ),
          tags$li("Click ", tags$strong("Push Results"), " during play to update daily results and game history."),
          tags$li("Click ", tags$strong("Finalize Day"), " after the final scores are complete to update player ratings and season standings.")
        )
      ),
      textInput(
        "sheet_url",
        "Sheet URL or ID",
        placeholder = "https://docs.google.com/spreadsheets/d/...",
        width = "100%"
      ),
      helpText(
        "Leave the URL blank to use the default sheet. ",
        "Each push updates ", tags$strong("DDC Results"), ", ", tags$strong("Daily Raw Results"),
        ", and ", tags$strong("Game Raw Results"), ". Finalizing also updates ",
        tags$strong("Player Ratings"), ", ",
        tags$strong("Season Raw Results"), ", and ", tags$strong("Season Standings"), "."
      ),
      verbatimTextOutput("sheet_push_status")
    ),
    mainPanel(
      h4("Schedule, Courts, Byes, & Scoring"),
      uiOutput("games_ui"),
      uiOutput("unique_games_ui"),
      uiOutput("manual_game_ui"),
      hr(),
      h4("Player Results"),
      uiOutput("shootout_resolution_ui"),
      DTOutput("player_table")
    )
  )
)

# ---------- SERVER ------------------------------------------------------------

server <- function(input, output, session) {
  session$allowReconnect(TRUE)  # allow automatic reconnect
  schedule_version <- reactiveVal(0)
  admin_unlocked <- reactiveVal(FALSE)
  finals_schedule_value <- reactiveVal(NULL)
  manual_games <- reactiveVal(empty_manual_games())
  manual_game_active <- reactiveVal(FALSE)
  current_set_id <- reactiveVal(NULL)
  contested_matchups <- reactiveVal(empty_contested_matchups())

  observe({
    controls <- c("push_sheets", "finalize_day")
    purrr::walk(controls, ~ {
      if (admin_unlocked()) shinyjs::enable(.x) else shinyjs::disable(.x)
    })
  })

  observeEvent(input$unlock_admin, {
    expected <- Sys.getenv("SCOREKEEPER_PASSWORD", "")
    if (!nzchar(expected)) {
      showNotification("SCOREKEEPER_PASSWORD is not configured.", type = "error", duration = 8)
      return()
    }

    if (identical(input$admin_password, expected)) {
      admin_unlocked(TRUE)
      shinyjs::disable("admin_password")
      shinyjs::disable("unlock_admin")
      showNotification("Scorekeeping unlocked.", type = "message", duration = 5)
    } else {
      showNotification("Incorrect admin password.", type = "error", duration = 5)
    }
  }, ignoreInit = TRUE)

  output$admin_status <- renderUI({
    if (admin_unlocked()) {
      tags$p(class = "text-success", tags$strong("Scorekeeping unlocked."))
    } else {
      tags$p(class = "text-muted", "Schedule setup is open. Scorekeeping is locked.")
    }
  })

  output$check_results_ui <- renderUI({
    sheet_url <- tryCatch(google_sheet_url(input$sheet_url), error = function(e) NULL)
    if (is.null(sheet_url)) {
      return(tagList(
        tags$button("Check Results", class = "btn btn-muted-red", disabled = NA),
        helpText("Configure a Google Sheet to share results.")
      ))
    }

    tagList(
      tags$a(
        "Check Results",
        href = sheet_url,
        target = "_blank",
        rel = "noopener noreferrer",
        class = "btn btn-muted-red",
        role = "button"
      ),
      helpText("Opens the shared results sheet in a separate browser tab.")
    )
  })

  observeEvent(input$load_standings_players, {
    result <- tryCatch({
      ss_id <- extract_sheet_id(input$sheet_url)
      gs_auth()
      players <- read_players_from_season_standings(ss_id)
      updateTextAreaInput(session, "players_raw", value = paste(players, collapse = "\n"))
      list(ok = TRUE, msg = "Loaded players from Season Standings.")
    }, error = function(e) {
      list(ok = FALSE, msg = paste0("Could not load players from Season Standings. Enter the opening order manually, or finalize a league day first. Details: ", conditionMessage(e)))
    })

    if (result$ok) {
      showNotification(result$msg, type = "message", duration = 5)
    } else {
      showNotification(result$msg, type = "warning", duration = 10)
    }
  }, ignoreInit = TRUE)
  
  players_vec <- reactive({
    req(input$players_raw)
    x <- str_split(input$players_raw, "\\r?\\n")[[1]] |> str_trim()
    x <- x[nzchar(x)]
    shiny::validate(shiny::need(length(x) >= 4, "Please enter at least 4 players (up to 19 supported)."))
    shiny::validate(shiny::need(length(x) <= 19, "Please limit to 19 players for this version."))
    x
  })

  observeEvent(input$make_schedule, {
    schedule_version(schedule_version() + 1)
    finals_schedule_value(NULL)
    manual_games(empty_manual_games())
    manual_game_active(FALSE)
    current_set_id(format(Sys.time(), "%Y%m%d%H%M%S"))
  }, ignoreInit = TRUE, priority = 100)
  
  prelim_schedule <- eventReactive(input$make_schedule, {
    players <- players_vec()
    mode <- format_mode_value(input$format_mode)

    if (mode == "group_final") {
      shiny::validate(shiny::need(length(players) >= 8, "Groups + Final requires at least 8 players."))
      shiny::validate(shiny::need(length(players) <= 19, "Groups + Final supports up to 19 players."))
      if (group_final_type(players) == "four_group") {
        make_four_group_prelim_schedule(players)
      } else if (group_final_type(players) == "three_group") {
        make_three_group_prelim_schedule(players)
      } else {
        make_two_group_prelim_schedule(players)
      }
    } else {
      shiny::validate(shiny::need(length(players) <= 12, "MoC supports 4-12 players. Use Groups + Finals for 13-19 players."))
      add_schedule_context(make_schedule(players), phase = "Main", group = "All")
    }
  }, ignoreInit = TRUE)

  prelim_scores_tbl <- reactive({
    req(prelim_schedule())
    scores_for_games(prelim_schedule()$games, input, schedule_version())
  })

  preliminary_results <- reactive({
    req(prelim_schedule())
    if (format_mode_value(input$format_mode) != "group_final") return(NULL)
    compute_group_prelim_results(prelim_schedule(), prelim_scores_tbl())
  })

  prelim_shootout_groups <- reactive({
    results <- preliminary_results()
    if (is.null(results) || !games_complete(prelim_scores_tbl())) return(list())
    find_shootout_groups(results)
  })

  resolved_preliminary_results <- reactive({
    results <- preliminary_results()
    if (is.null(results)) return(NULL)
    apply_shootout_resolutions(results, prelim_shootout_groups(), input)
  })

  schedule <- reactive({
    req(prelim_schedule())
    finals <- finals_schedule_value()
    games <- prelim_schedule()$games
    byes <- prelim_schedule()$byes

    if (!is.null(finals)) {
      games <- bind_rows(games, finals$games)
      byes <- bind_byes(byes, finals$byes)
    }

    if (nrow(manual_games()) > 0) {
      games <- bind_rows(games, manual_games())
    }

    list(
      games = games %>%
        arrange(factor(phase, levels = c("Main", "Preliminary", "Finals", "Manual")), group, round, court, game_id),
      byes = byes,
      groups = prelim_schedule()$groups
    )
  })

  # Collect scores directly from inputs (updates instantly as you type)
  scores_tbl <- reactive({
    req(schedule())
    scores_for_games(schedule()$games, input, schedule_version())
  })

  output$finals_controls <- renderUI({
    if (!admin_unlocked() || format_mode_value(input$format_mode) != "group_final") return(NULL)
    if (is.null(prelim_schedule())) return(NULL)
    if (!games_complete(prelim_scores_tbl())) {
      return(tags$p(class = "text-muted", "Finish preliminary scores before generating finals."))
    }
    unresolved <- unresolved_shootout_labels(prelim_shootout_groups(), input)
    if (length(unresolved) > 0) {
      return(tags$p(class = "text-warning", "Resolve preliminary shootouts before generating finals."))
    }
    if (!is.null(finals_schedule_value())) {
      return(tags$p(class = "text-success", "Finals schedule generated."))
    }
    tagList(
      br(),
      actionButton("generate_finals", "Generate Finals", class = "btn-info")
    )
  })

  observeEvent(input$generate_finals, {
    req(admin_unlocked())
    req(format_mode_value(input$format_mode) == "group_final")
    req(games_complete(prelim_scores_tbl()))
    req(length(unresolved_shootout_labels(prelim_shootout_groups(), input)) == 0)
    if (group_final_type(players_vec()) == "four_group") {
      finals_schedule_value(
        make_four_group_finals_schedule(
          prelim_schedule(),
          prelim_scores_tbl(),
          resolved_preliminary_results()
        )
      )
    } else if (group_final_type(players_vec()) == "three_group") {
      finals_schedule_value(
        make_three_group_finals_schedule(
          prelim_schedule(),
          prelim_scores_tbl(),
          resolved_preliminary_results()
        )
      )
    } else {
      finals_schedule_value(make_two_group_finals_schedule(
        prelim_schedule(),
        prelim_scores_tbl(),
        resolved_preliminary_results()
      ))
    }
  }, ignoreInit = TRUE)

  output$manual_game_button_ui <- renderUI({
    if (!admin_unlocked() || is.null(prelim_schedule())) return(NULL)

    tagList(
      br(),
      actionButton("open_manual_game", "Add Game", class = "btn-info")
    )
  })

  observeEvent(input$open_manual_game, {
    req(admin_unlocked())
    req(prelim_schedule())
    manual_game_active(TRUE)
  }, ignoreInit = TRUE)

  output$manual_game_ui <- renderUI({
    if (!admin_unlocked() || is.null(prelim_schedule())) return(NULL)
    player_choices <- players_vec()
    input_enabled <- isTRUE(manual_game_active())
    maybe_disabled <- function(input_control) {
      if (input_enabled) input_control else shinyjs::disabled(input_control)
    }

    tagList(
      hr(),
      h4("Add Game"),
      if (!input_enabled) tags$p(class = "text-muted", "Select Add Game in the left panel to choose players."),
      maybe_disabled(selectInput("manual_a1", "Team A player 1", choices = c("", player_choices))),
      maybe_disabled(selectInput("manual_a2", "Team A player 2", choices = c("", player_choices))),
      maybe_disabled(selectInput("manual_b1", "Team B player 1", choices = c("", player_choices))),
      maybe_disabled(selectInput("manual_b2", "Team B player 2", choices = c("", player_choices))),
      maybe_disabled(checkboxInput("manual_counts", "Counts in standings", value = TRUE)),
      maybe_disabled(actionButton("add_manual_game", "Add Selected Game", class = "btn-info"))
    )
  })

  observeEvent(input$add_manual_game, {
    req(admin_unlocked())
    req(schedule())
    req(manual_game_active())

    selected <- c(input$manual_a1, input$manual_a2, input$manual_b1, input$manual_b2)
    selected <- selected[nzchar(selected)]
    if (length(selected) != 4 || length(unique(selected)) != 4) {
      showNotification("Select four distinct players for the added game.", type = "error", duration = 6)
      return()
    }

    existing_ids <- c(schedule()$games$game_id, manual_games()$game_id)
    next_id <- if (length(existing_ids) == 0) 1L else max(existing_ids, na.rm = TRUE) + 1L
    next_round <- max(schedule()$games$round, na.rm = TRUE) + 1L

    manual_games(bind_rows(
      manual_games(),
      make_manual_game(
        game_id = next_id,
        round_number = next_round,
        team_a = selected[1:2],
        team_b = selected[3:4],
        count_in_standings = isTRUE(input$manual_counts)
      )
    ))

    showNotification("Added manual game.", type = "message", duration = 4)
    manual_game_active(FALSE)
  }, ignoreInit = TRUE)
  
  # AUTO-SAVE state to LocalStorage whenever players/scores/schedule change
  observe({
    if (is.null(schedule())) return()
    st <- list(
      players_raw = if (!is.null(input$players_raw)) input$players_raw else "",
      format_mode = input$format_mode %||% "single",
      scores = scores_tbl() |> as.list()  # list of columns: game_id, scoreA, scoreB
    )
    session$sendCustomMessage("saveState", st)
  })
  
  # On connect / refresh: ask browser for saved state
  observe({
    session$sendCustomMessage("requestState", TRUE)
  })
  
  # When saved state arrives, restore players and (after schedule) the scores
  observeEvent(input$saved_state, {
    if (is.null(input$saved_state) || !nzchar(input$saved_state)) return()
    dat <- tryCatch(jsonlite::fromJSON(input$saved_state), error=function(e) NULL)
    if (is.null(dat)) return()
    
    # Restore players text if empty
    if (!is.null(dat$players_raw) && nzchar(dat$players_raw) &&
        (is.null(input$players_raw) || !nzchar(input$players_raw))) {
      updateTextAreaInput(session, "players_raw", value = dat$players_raw)
    }

    restored_mode <- format_mode_value(dat$format_mode)
    if (!is.null(restored_mode) && restored_mode %in% c("single", "group_final")) {
      updateRadioButtons(session, "format_mode", selected = restored_mode)
    }
    
    # Keep restored players/format only. Scores start blank on each generated schedule.
  }, ignoreInit = FALSE)
  
  # Build the schedule UI (with byes under Team B)
  output$games_ui <- renderUI({
    req(schedule())
    sch  <- schedule()$games
    byes <- schedule()$byes  # tibble(round, byes) or NULL
    elems <- list()
    score_value <- function(prefix, gid) {
      value <- isolate(input[[score_input_id(prefix, gid, schedule_version())]])
      if (is.null(value)) NA else value
    }
    score_input <- function(prefix, gid) {
      input_control <- numericInput(
        score_input_id(prefix, gid, schedule_version()),
        prefix,
        value = score_value(prefix, gid),
        min = 0,
        step = 1
      )
      if (admin_unlocked()) input_control else shinyjs::disabled(input_control)
    }

    sections <- sch %>%
      distinct(phase, group) %>%
      arrange(factor(phase, levels = c("Main", "Preliminary", "Finals")), group)

    for (section_idx in seq_len(nrow(sections))) {
      phase_name <- sections$phase[section_idx]
      group_name <- sections$group[section_idx]
      section_games <- sch %>%
        filter(phase == phase_name, group == group_name) %>%
        arrange(round, court, game_id)

      if (!(phase_name == "Main" && group_name == "All")) {
        elems <- append(elems, list(h4(sprintf("%s - %s", phase_name, group_name))))
      }

      for (r in sort(unique(section_games$round))) {
        sub <- section_games %>% dplyr::filter(round == r) %>% dplyr::arrange(court)
        elems <- append(elems, list(div(class="round-header", strong(sprintf("Round %d", r)))))

        round_byes <- NULL
        if (!is.null(byes)) {
          b <- byes %>% dplyr::filter(phase == phase_name, group == group_name, round == r)
          if (nrow(b) == 1 && !is.na(b$byes) && nzchar(b$byes)) round_byes <- paste0("Byes: ", b$byes)
        }

        for (i in seq_len(nrow(sub))) {
          gid <- sub$game_id[i]
          score_column <- if (admin_unlocked()) {
            column(
              5,
              div(class = "score-box small-input",
                  score_input("A", gid)
              ),
              div(class = "score-box small-input",
                  score_input("B", gid)
              )
            )
          } else {
            NULL
          }

          elems <- append(elems, list(
            fluidRow(
              column(
                if (admin_unlocked()) 7 else 12,
                strong(sprintf("Game %d (Court %d):", gid, sub$court[i])),
                div(sprintf("Team A: %s", sub$teamA_display[i])),
                div(sprintf("Team B: %s", sub$teamB_display[i])),
                if (!isTRUE(sub$count_in_standings[i])) div(class="bye-line", "Does not count in standings"),
                if (!is.null(round_byes)) div(class="bye-line", round_byes)
              ),
              score_column
            ),
            hr()
          ))
        }
      }
    }
    do.call(tagList, elems)
  })

  output$unique_games_ui <- renderUI({
    req(schedule())
    prior <- contested_matchups() %>%
      filter(as.Date(`League Date`) == as.Date(input$league_date %||% Sys.Date()))

    if (nrow(prior) == 0) return(NULL)

    unique_games <- schedule()$games %>%
      mutate(matchup_key = canonical_matchup(teamA, teamB)) %>%
      filter(!(matchup_key %in% prior$matchup_key)) %>%
      arrange(round, court, game_id)

    tagList(
      hr(),
      h4("Unique Games Not Yet Contested Today"),
      if (nrow(unique_games) == 0) {
        tags$p(class = "text-muted", "Every game in this schedule has already been contested today.")
      } else {
        tags$ul(
          purrr::map(seq_len(nrow(unique_games)), function(i) {
            tags$li(sprintf(
              "Round %d, Court %d: %s vs %s",
              unique_games$round[i],
              unique_games$court[i],
              unique_games$teamA_display[i],
              unique_games$teamB_display[i]
            ))
          })
        )
      }
    )
  })
  
  player_results <- reactive({
    req(schedule())
    if (format_mode_value(input$format_mode) == "group_final" && group_final_type(players_vec()) == "two_group") {
      return(compute_two_group_results(prelim_schedule(), prelim_scores_tbl(), finals_schedule_value(), scores_tbl()))
    }
    if (format_mode_value(input$format_mode) == "group_final" && group_final_type(players_vec()) %in% c("three_group", "four_group") && is.null(finals_schedule_value())) {
      return(preliminary_results())
    }
    counted_games <- schedule()$games %>% filter(count_in_standings)
    counted_scores <- scores_tbl() %>% semi_join(counted_games, by = "game_id")
    compute_player_results(players_in_games(counted_games, players_vec()), counted_games, counted_scores)
  })

  current_shootout_groups <- reactive({
    req(player_results())
    if (format_mode_value(input$format_mode) == "group_final") {
      prelim_groups <- prelim_shootout_groups()
      if (length(unresolved_shootout_labels(prelim_groups, input)) > 0) return(prelim_groups)

      finals <- finals_schedule_value()
      if (is.null(finals)) return(list())
      finals_scores <- scores_tbl() %>% semi_join(finals$games, by = "game_id")
      if (!games_complete(finals_scores)) return(list())
    } else if (!games_complete(scores_tbl())) {
      return(list())
    }

    find_shootout_groups(player_results())
  })

  output$shootout_resolution_ui <- renderUI({
    if (!admin_unlocked()) return(NULL)
    groups <- current_shootout_groups()
    if (length(groups) == 0) return(NULL)

    tagList(
      div(
        class = "well",
        h4("Shootout Resolution"),
        purrr::map(groups, function(group_info) {
          players <- unlist(group_info$players)
          seeds <- unlist(group_info$seeds)
          players <- players[order(seeds)]
          seeds <- sort(seeds)

          if (length(players) == 3) {
            top_seed <- players[1]
            lower_seeds <- players[2:3]
            first_winner <- input[[paste0(group_info$id, "_first_winner")]] %||% ""
            final_choices <- if (nzchar(first_winner)) c(top_seed, first_winner) else top_seed

            return(tagList(
              tags$strong(group_info$label),
              div(
                class = "bye-line",
                sprintf(
                  "First shootout: %s vs %s. Winner advances to play %s.",
                  lower_seeds[1],
                  lower_seeds[2],
                  top_seed
                )
              ),
              fluidRow(
                column(
                  6,
                  selectInput(
                    paste0(group_info$id, "_first_winner"),
                    "First shootout winner",
                    choices = c("", lower_seeds),
                    selected = first_winner
                  )
                ),
                column(
                  6,
                  selectInput(
                    paste0(group_info$id, "_final_winner"),
                    "Second shootout winner",
                    choices = c("", final_choices),
                    selected = input[[paste0(group_info$id, "_final_winner")]] %||% ""
                  )
                )
              )
            ))
          }

          tagList(
            tags$strong(group_info$label),
            fluidRow(
              column(
                6,
                selectInput(
                  paste0(group_info$id, "_winner"),
                  "Winner",
                  choices = c("", players),
                  selected = input[[paste0(group_info$id, "_winner")]] %||% ""
                )
              ),
              column(
                6,
                selectInput(
                  paste0(group_info$id, "_loser"),
                  "Loser",
                  choices = c("", players),
                  selected = input[[paste0(group_info$id, "_loser")]] %||% ""
                )
              )
            )
          )
        })
      )
    )
  })

  output$player_table <- renderDT({
    req(player_results())
    tbl <- player_results()
    hidden_targets <- which(names(tbl) == "Seed") - 1
    datatable(
      tbl,
      rownames = FALSE,
      options = list(
        dom = "tip",
        pageLength = 25,
        columnDefs = list(list(visible = FALSE, targets = hidden_targets))
      )
    ) %>%
      formatPercentage("Win %", digits = 1) %>%
      formatStyle(
        "Rank",
        fontWeight = styleEqual("Shootout", "bold"),
        color = styleEqual("Shootout", "#b45309")
      )
  })

  output$sheet_push_status <- renderText({
    sheet_push_status()
  })

  sheet_push_status <- reactiveVal("")

  build_result_tabs <- function(include_season = FALSE) {
      shootout_groups <- current_shootout_groups()
      unresolved <- unresolved_shootout_labels(shootout_groups, input)
      if (length(unresolved) > 0) {
        stop(
          paste0(
            "Resolve the shootout before pushing: ",
            paste(unresolved, collapse = "; ")
          ),
          call. = FALSE
        )
      }

      export_scores <- played_scores(scores_tbl())
      export_games <- played_games(schedule()$games, scores_tbl())
      if (nrow(export_games) == 0) {
        stop("Enter at least one real score before pushing results.", call. = FALSE)
      }

      tbl <- compute_player_results(
        players_in_games(export_games, players_vec()),
        export_games,
        export_scores
      )
      tbl <- apply_shootout_resolutions(tbl, shootout_groups, input)
      req(nrow(tbl) > 0)
      ss_id <- extract_sheet_id(input$sheet_url)
      league_date <- input$league_date %||% Sys.Date()
      set_id <- current_set_id() %||% format(Sys.time(), "%Y%m%d%H%M%S")
      gs_auth()

      game_set_raw <- game_results_for_history(
        export_games,
        export_scores,
        league_date,
        set_id
      )
      game_raw <- update_game_raw_results(
        read_game_raw_results(ss_id),
        game_set_raw,
        league_date,
        set_id
      )
      complete_set_tbl <- game_raw %>%
        filter(
          as.Date(`League Date`) == as.Date(league_date),
          `Set ID` == set_id
        ) %>%
        compute_results_from_game_raw()
      set_raw <- daily_set_results(complete_set_tbl, league_date, set_id)
      daily_raw <- update_daily_raw_results(
        read_daily_raw_results(ss_id),
        set_raw,
        league_date,
        set_id
      )
      daily_tbl <- compute_daily_results(daily_raw, league_date)
      tabs <- if (include_season) list() else list("DDC Results" = daily_tbl)

      if (!include_season && format_mode_value(input$format_mode) == "group_final" && group_final_type(players_vec()) == "two_group") {
        prelim_groups <- prelim_shootout_groups()
        prelim_unresolved <- unresolved_shootout_labels(prelim_groups, input)
        if (length(prelim_unresolved) > 0) {
          stop(
            paste0(
              "Resolve the preliminary shootout before pushing: ",
              paste(prelim_unresolved, collapse = "; ")
            ),
            call. = FALSE
          )
        }

        prelim_tbl <- apply_shootout_resolutions(resolved_preliminary_results(), prelim_groups, input)
        tabs[["Prelim Results"]] <- prelim_tbl
      }

      if (!include_season) {
        tabs[["Daily Raw Results"]] <- daily_raw
        tabs[["Game Raw Results"]] <- game_raw
      }

      if (include_season) {
        if (format_mode_value(input$format_mode) == "group_final" && is.null(finals_schedule_value())) {
          stop("Generate finals before finalizing a grouped day.", call. = FALSE)
        }
        season_raw <- update_season_raw_results(
          read_season_raw_results(ss_id),
          daily_results_for_season(daily_tbl, league_date),
          league_date
        )
        tabs[["Daily Raw Results"]] <- daily_raw
        tabs[["Game Raw Results"]] <- game_raw
        tabs[["Player Ratings"]] <- compute_elo_ratings(game_raw)
        tabs[["Season Raw Results"]] <- season_raw
        tabs[["Season Standings"]] <- compute_season_standings(season_raw)
      }

      list(
        sheet_id = ss_id,
        tabs = tabs,
        played_matchups = contested_matchups_from_games(export_games, league_date)
      )
  }

  push_tabs <- function(include_season = FALSE) {
    built <- build_result_tabs(include_season = include_season)
    format_sheets <- character(0)
    sheet_url <- push_result_tabs_to_sheet(
      built$tabs,
      built$sheet_id,
      format_sheets = format_sheets
    )
    contested_matchups(
      bind_rows(contested_matchups(), built$played_matchups) %>%
        distinct()
    )
    if (include_season) {
      paste0("Day finalized; game history, player ratings, and season standings updated.\n", sheet_url)
    } else {
      paste0("Results and game history pushed successfully.\n", sheet_url)
    }
  }

  observeEvent(input$push_sheets, {
    req(admin_unlocked())
    sheet_push_status("Pushing results...")
    result <- tryCatch({
      list(ok = TRUE, msg = push_tabs(include_season = FALSE))
    }, error = function(e) {
      list(ok = FALSE, msg = paste0("Push failed: ", conditionMessage(e)))
    })

    if (result$ok) {
      showNotification("Results and game history pushed to Google Sheet.", type = "message", duration = 5)
    } else {
      showNotification(result$msg, type = "error", duration = 8)
    }
    sheet_push_status(result$msg)
  }, ignoreInit = TRUE)

  observeEvent(input$finalize_day, {
    req(admin_unlocked())
    sheet_push_status("Finalizing day and updating season standings...")
    result <- tryCatch({
      list(ok = TRUE, msg = push_tabs(include_season = TRUE))
    }, error = function(e) {
      list(ok = FALSE, msg = paste0("Finalize failed: ", conditionMessage(e)))
    })

    if (result$ok) {
      showNotification("Day finalized; game history, player ratings, and season standings updated.", type = "message", duration = 5)
    } else {
      showNotification(result$msg, type = "error", duration = 8)
    }
    sheet_push_status(result$msg)
  }, ignoreInit = TRUE)
  
  # No-op observer just to register keepalive input (so it shows as active)
  observeEvent(input$keepalive, { }, ignoreInit = TRUE)
}

shinyApp(ui, server)
