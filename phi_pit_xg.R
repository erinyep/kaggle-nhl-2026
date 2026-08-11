library(nhlscraper)

# Find last PHI vs PIT game by scanning schedule backwards from today
cat("Searching for last PHI vs PIT game...\n")

teams_df <- nhlscraper::teams()
phi_id   <- teams_df$teamId[teams_df$teamTriCode == "PHI"]
pit_id   <- teams_df$teamId[teams_df$teamTriCode == "PIT"]
cat(sprintf("PHI team ID: %d | PIT team ID: %d\n", phi_id, pit_id))

last_phi_pit_game <- NULL
dates <- seq(Sys.Date(), Sys.Date() - 200, by = "-1 day")

for (d in as.character(dates)) {
  s <- tryCatch(nhlscraper::schedule(d), error = function(e) NULL)
  if (is.null(s) || nrow(s) == 0) next
  if (!all(c("homeTeamTriCode", "awayTeamTriCode", "gameState") %in% names(s))) next
  phi_pit <- s[
    s$gameState == "OFF" &
    ((s$homeTeamTriCode == "PHI" & s$awayTeamTriCode == "PIT") |
     (s$homeTeamTriCode == "PIT" & s$awayTeamTriCode == "PHI")),
  ]
  if (nrow(phi_pit) > 0) {
    last_phi_pit_game <- phi_pit[1, ]
    cat(sprintf("Found game on %s: %s @ %s (gameId: %s)\n",
                d, phi_pit$awayTeamTriCode[1], phi_pit$homeTeamTriCode[1], phi_pit$gameId[1]))
    break
  }
}

if (is.null(last_phi_pit_game)) {
  stop("No completed PHI vs PIT game found in the last 200 days.")
}

game_id   <- last_phi_pit_game$gameId
home_team <- last_phi_pit_game$homeTeamTriCode
away_team <- last_phi_pit_game$awayTeamTriCode

# Fetch play-by-play and compute xG
cat(sprintf("\nFetching play-by-play for game %s...\n", game_id))
pbp <- nhlscraper::gc_play_by_play(game_id)

pbp_xg <- nhlscraper::calculate_expected_goals(pbp, model = 2)

shots <- pbp_xg[
  pbp_xg$typeDescKey %in% c("goal", "shot-on-goal", "missed-shot", "blocked-shot") &
  !(pbp_xg$situationCode %in% c("0101", "1010")),
]
shots$isGoal <- as.integer(shots$typeDescKey == "goal")

# xG and goals by team
sum_team <- function(tid, label) {
  t <- shots[shots$eventOwnerTeamId == tid, ]
  data.frame(
    Team         = label,
    Shots        = sum(t$typeDescKey == "shot-on-goal"),
    Goals        = sum(t$isGoal),
    xG           = round(sum(t$xG, na.rm = TRUE), 2),
    HighDangerxG = round(sum(t$xG[t$xG >= 0.20], na.rm = TRUE), 2),
    Fenwick      = nrow(t[t$typeDescKey %in% c("goal","shot-on-goal","missed-shot"), ]),
    Corsi        = nrow(t)
  )
}

phi_row <- teams_df[teams_df$teamTriCode == "PHI", ]
pit_row <- teams_df[teams_df$teamTriCode == "PIT", ]

results <- rbind(
  sum_team(phi_row$teamId, paste0("PHI", if (home_team == "PHI") " (Home)" else " (Away)")),
  sum_team(pit_row$teamId, paste0("PIT", if (home_team == "PIT") " (Home)" else " (Away)"))
)

# --- Print readout ---
summary_row <- nhlscraper::gc_summary(game_id)
game_date   <- tryCatch(summary_row$gameDate, error = function(e) "unknown date")

cat("\n========================================\n")
cat(sprintf("  %s @ %s\n", away_team, home_team))
cat(sprintf("  Game ID: %s  |  Date: %s\n", game_id, game_date))
cat("========================================\n")
cat(sprintf("  Final Score:  %s %d  –  %s %d\n",
            away_team, sum(shots$isGoal[shots$eventOwnerTeamId == pit_row$teamId & away_team == "PIT"], na.rm=TRUE) +
                       sum(shots$isGoal[shots$eventOwnerTeamId == phi_row$teamId & away_team == "PHI"], na.rm=TRUE),
            home_team, 0))  # placeholder; pull from summary

# Simpler: get final score from summary
final_home <- tryCatch(summary_row$homeScore, error = function(e) NA)
final_away <- tryCatch(summary_row$awayScore, error = function(e) NA)
cat(sprintf("  Final Score:  %s %s  –  %s %s\n",
            away_team, final_away, home_team, final_home))
cat("----------------------------------------\n")
cat(sprintf("  %-20s  %5s  %5s  %6s  %8s  %7s  %6s\n",
            "Team", "SOG", "Goals", "xG", "HiDangxG", "Fenwick", "Corsi"))
cat("----------------------------------------\n")
for (i in seq_len(nrow(results))) {
  r <- results[i, ]
  cat(sprintf("  %-20s  %5d  %5d  %6.2f  %8.2f  %7d  %6d\n",
              r$Team, r$Shots, r$Goals, r$xG, r$HighDangerxG, r$Fenwick, r$Corsi))
}
cat("========================================\n")

# Per-period xG
cat("\nxG by Period (model v2):\n")
cat(sprintf("  %-20s  %s\n", "Team", paste(sprintf("P%-4d", 1:3), collapse = "  ")))
cat("  ------------------------------------\n")
for (tri in c("PHI", "PIT")) {
  tid <- teams_df$teamId[teams_df$teamTriCode == tri]
  role <- if (home_team == tri) "(Home)" else "(Away)"
  xg_by_period <- sapply(1:3, function(p) {
    t <- shots[shots$eventOwnerTeamId == tid & shots$period == p, ]
    round(sum(t$xG, na.rm = TRUE), 2)
  })
  cat(sprintf("  %-20s  %s\n",
              paste0(tri, " ", role),
              paste(sprintf("%-6.2f", xg_by_period), collapse = "  ")))
}
cat("\n")

# --- Visuals ---
cat("Generating shot location maps and cumulative xG chart...\n")

ig_game_shot_locations(game = game_id, model = 2, team = "H", save = TRUE)
cat(sprintf("  Saved: ig_shot_locs_%s_home_xG_v2.png\n", game_id))

ig_game_shot_locations(game = game_id, model = 2, team = "A", save = TRUE)
cat(sprintf("  Saved: ig_shot_locs_%s_away_xG_v2.png\n", game_id))

ig_game_cumulative_expected_goals(game = game_id, model = 2, save = TRUE)
cat(sprintf("  Saved: ig_cum_xG_%s_xG_v2.png\n", game_id))
