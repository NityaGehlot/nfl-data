# Run from the repo root: Rscript scripts/tests/test_defense_helpers.R
source("scripts/defense_helpers.R")

failures <- 0
check <- function(desc, actual, expected) {
  if (!isTRUE(all.equal(actual, expected))) {
    failures <<- failures + 1
    cat("FAIL:", desc, "\n  expected:", format(expected), "\n  actual:  ", format(actual), "\n")
  } else cat("ok:", desc, "\n")
}

rows <- data.frame(
  week = c(1, 1, 1, 2, 2, 1, 1),
  team = c("KC", "KC", "KC", "KC", "KC", "BUF", "BUF"),
  opponent_team = c("BUF", "BUF", "BUF", "MIA", "MIA", "KC", "KC"),
  position = c("QB", "RB", "WR", "QB", "WR", "QB", "WR"),
  passing_yards = c(300, 0, 0, 200, 0, 150, 0),
  passing_tds = c(3, 0, 0, 1, 0, 1, 0),
  rushing_yards = c(10, 100, 0, 0, 0, 20, 0),
  rushing_tds = c(0, 1, 0, 0, 0, 0, 0),
  receiving_yards = c(0, 20, 120, 0, 90, 0, 60),
  receiving_tds = c(0, 0, 2, 0, 1, 0, 1),
  fantasy_points_ppr = c(25, 18, 26, 12, 15, 9, 12),
  stringsAsFactors = FALSE
)
t <- compute_defense_table(rows)
buf <- t[t$defense == "BUF", ]
kc <- t[t$defense == "KC", ]
check("BUF allowed 300 pass yds in 1 game", buf$pass_yds_pg, 300)
check("BUF allowed 110 rush yds", buf$rush_yds_pg, 110)
check("BUF allowed 26 WR points", buf$fpa_wr_pg, 26)
check("KC allowed 150 pass yds", kc$pass_yds_pg, 150)
check("KC is the toughest pass defense (rank 1)", kc$rank_pass, 1L)
check("BUF is the easiest pass defense", buf$rank_pass, 3L)
check("games counted per defense", t[t$defense == "MIA", ]$games, 1L)
check("tiers", matchup_tier(c(1, 16, 32)), c("tough", "average", "easy"))
j <- defense_json(t, 2026, 2)
check("json has every defense", sort(names(j$teams)), c("BUF", "KC", "MIA"))
check("json ranks", j$teams$KC$ranks$pass, 1L)


# ---- Team defense weekly files: points allowed, placeholder weeks ----
sched <- data.frame(
  season = 2026, week = c(1, 1, 2),
  home_team = c("CHI", "KC", "CHI"), away_team = c("CAR", "BUF", "DET"),
  home_score = c(17, 24, NA), away_score = c(35, 20, NA),
  stringsAsFactors = FALSE
)
pa <- points_allowed_table(sched)
check("CHI allowed CAR's 35 in week 1", pa$points_allowed[pa$team == "CHI" & pa$week == 1], 35)
check("CAR allowed 17", pa$points_allowed[pa$team == "CAR" & pa$week == 1], 17)
check("unplayed game has no points allowed yet", is.na(pa$points_allowed[pa$team == "CHI" & pa$week == 2]), TRUE)

check("shutout scores 10", points_allowed_score(0), 10)
check("1-6 scores 7", points_allowed_score(6), 7)
check("7-13 scores 4", points_allowed_score(13), 4)
check("14-20 scores 1", points_allowed_score(20), 1)
check("21-27 scores 0", points_allowed_score(27), 0)
check("28-34 scores -1", points_allowed_score(34), -1)
check("35+ scores -4", points_allowed_score(35), -4)
check("unknown scores 0", points_allowed_score(NA), 0)

tmp_real <- tempfile(fileext = ".json"); tmp_fake <- tempfile(fileext = ".json")
writeLines('{"1":{"player_id":"DEF_CHI","opponent_team":"CAR"},"2":{"player_id":"DEF_KC","opponent_team":""}}', tmp_real)
writeLines('{"1":{"player_id":"DEF_CHI","opponent_team":""},"2":{"player_id":"DEF_KC","opponent_team":""}}', tmp_fake)
check("a file with real games is kept", defense_file_is_placeholder(tmp_real), FALSE)
check("an all-placeholder file is rewritten", defense_file_is_placeholder(tmp_fake), TRUE)
check("a missing file counts as placeholder", defense_file_is_placeholder(tempfile()), TRUE)

if (failures > 0) {
  cat("\n", failures, "test(s) failed\n")
  quit(status = 1)
}
cat("\nAll defense helper tests passed\n")
